"""Generate dairy-farm agent parameters from county inventory and farm characteristics.

County inventory is authoritative for county farm, organic-farm, and cow totals.
MWBE is assigned statewide at exactly 35% (rounded to the nearest farm).
Herd sizes are sampled from the supplied probability distribution, then
proportionally adjusted within each county to match its cow total exactly.
Organic farms are allocated within each county using the four group-specific
organic probabilities, while matching each county's organic-farm count exactly.

Outputs:
    Dairies_12_02_2026.json
    Dairies_generation_audit.csv

Requires pandas and numpy.

Original programming for one combination of sales class and MWBE programmed by RBB, then refactored
and options added by OpenAI, 11-30-2026, with dramatic restructuring. On 12-01-2026, restructured again
to ensure county counts were appropriate.

Note that 507 organic farms are produced, whereas 605 are reported for the state.  Originally, the
county-level statistics summed to 517 organic farms, but Franklin County had ten more organic farms than
total farms and so that count was reduced manually.
"""
from __future__ import annotations

import json
import math
import random
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd

# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------
DATA_DIR = Path(r"F:\NY_FFAR\Agent_Parms_BEEF")
COUNTY_INVENTORY_FILE = DATA_DIR / "County_Dairy_Farms_Inventory.csv"
FARM_CHARACTERISTICS_FILE = DATA_DIR / "Farmer_Characteristics_Wrapped.csv"
HERD_SIZE_FILE = DATA_DIR / "Probability_of_Herd_Size.csv"
COUNTY_CENTROIDS_FILE = DATA_DIR / "NY_County_Centroids.csv"
OUTPUT_FILE = DATA_DIR / "Dairies_12_02_2026.json"
AUDIT_FILE = DATA_DIR / "Dairies_generation_audit.csv"

RANDOM_SEED = None  # Set to an integer for reproducible output.
PROPORTION_MWBE = 0.35
MIN_RISK_TOLERANCE = 10
MAX_RISK_TOLERANCE = 90
JITTER_DEG = 0.1
LARGE_HERD_THRESHOLD = 300

BEEF_CONV_PRODUCTION_COST_MEAN = 0.50
BEEF_CONV_PRODUCTION_COST_SD = 0.05
BEEF_ORG_PRODUCTION_COST_MEAN = 0.65
BEEF_ORG_PRODUCTION_COST_SD = 0.08

SALES_CLASS_LARGE = "GCFI $1 million or more"
SALES_CLASS_SMALL = "GCFI less than $1 million"
MWBE_CLASS = "MWBE"
NON_MWBE_CLASS = "Not MWBE"

REQUIRED_CHARACTERISTICS = (
    "organic_farm", "local_farm", "infi", "operated_acres",
    "cropland_harvested_acres", "young", "beginning",
    "no_till_acres_pct", "reduced_till_acres_pct", "owns_morethan50pct",
)


# -----------------------------------------------------------------------------
# Input loading and validation
# -----------------------------------------------------------------------------
def require_columns(frame: pd.DataFrame, required: set[str], filename: str) -> None:
    missing = required - set(frame.columns)
    if missing:
        raise ValueError(f"{filename} is missing columns: {', '.join(sorted(missing))}")


def load_inputs():
    counties = pd.read_csv(COUNTY_INVENTORY_FILE)
    characteristics = pd.read_csv(FARM_CHARACTERISTICS_FILE)
    herd_probabilities = pd.read_csv(HERD_SIZE_FILE)
    centroids = pd.read_csv(COUNTY_CENTROIDS_FILE)
    for frame in (counties, characteristics, herd_probabilities, centroids):
        frame.columns = frame.columns.str.strip()

    require_columns(counties, {
        "fips", "county_name", "commercial_dairy_farms",
        "commercial_dairy_inventory", "organic_dairy_farms",
    }, COUNTY_INVENTORY_FILE.name)
    require_columns(characteristics, {
        "sales_class_agg", "mwbe_fct", "variable_name", "mean", "total_n", "se",
    }, FARM_CHARACTERISTICS_FILE.name)
    require_columns(herd_probabilities, {"Herd_Size", "Proportion"}, HERD_SIZE_FILE.name)
    require_columns(centroids, {
        "fips", "county_centroid_lat", "county_centroid_lon",
    }, COUNTY_CENTROIDS_FILE.name)
    return counties, characteristics, herd_probabilities, centroids


def prepare_inputs(counties, characteristics, herd_probabilities, centroids):
    counties = counties.copy()
    characteristics = characteristics.copy()
    herd_probabilities = herd_probabilities.copy()
    centroids = centroids.copy()

    count_columns = (
        "fips", "commercial_dairy_farms", "commercial_dairy_inventory",
        "organic_dairy_farms",
    )
    for col in count_columns:
        counties[col] = pd.to_numeric(counties[col], errors="raise")
        if not np.isfinite(counties[col]).all() or not np.allclose(
            counties[col], np.round(counties[col])
        ):
            raise ValueError(f"County field {col!r} must contain finite whole numbers.")
        counties[col] = counties[col].astype(int)

    if counties["fips"].duplicated().any():
        raise ValueError("County inventory contains duplicate FIPS codes.")
    if (counties["commercial_dairy_farms"] < 0).any():
        raise ValueError("County farm counts cannot be negative.")
    if (counties["commercial_dairy_inventory"] < 0).any():
        raise ValueError("County cow inventories cannot be negative.")
    if (counties["organic_dairy_farms"] < 0).any():
        raise ValueError("County organic farm counts cannot be negative.")
    # Note on the following line, Franklin County reports 64 organic farms and 55 total farms.  Organic was dropped to 55.
    if (counties["organic_dairy_farms"] > counties["commercial_dairy_farms"]).any():
        raise ValueError("A county's organic farm count exceeds its total farm count.")

    for col in ("mean", "total_n", "se"):
        characteristics[col] = pd.to_numeric(characteristics[col], errors="coerce")

    herd_probabilities["Herd_Size"] = pd.to_numeric(
        herd_probabilities["Herd_Size"], errors="raise"
    )
    herd_probabilities["Proportion"] = pd.to_numeric(
        herd_probabilities["Proportion"], errors="raise"
    )
    if (herd_probabilities["Herd_Size"] < 1).any() or not np.allclose(
        herd_probabilities["Herd_Size"], np.round(herd_probabilities["Herd_Size"])
    ):
        raise ValueError("Herd_Size must contain positive whole numbers.")
    if (herd_probabilities["Proportion"] < 0).any() or not np.isfinite(
        herd_probabilities["Proportion"]
    ).all() or herd_probabilities["Proportion"].sum() <= 0:
        raise ValueError("Herd-size proportions must be finite, nonnegative, and sum > 0.")
    herd_probabilities["Herd_Size"] = herd_probabilities["Herd_Size"].astype(int)
    centroids["fips"] = pd.to_numeric(centroids["fips"], errors="raise").astype(int)
    if centroids["fips"].duplicated().any():
        raise ValueError("Centroid file contains duplicate FIPS codes.")
    centroid_lookup = {int(row.fips): row for row in centroids.itertuples(index=False)}
    return counties, characteristics, herd_probabilities, centroid_lookup


def build_characteristic_lookup(characteristics: pd.DataFrame):
    lookup = {}
    for key, group in characteristics.groupby(
        ["sales_class_agg", "mwbe_fct", "variable_name"], dropna=False
    ):
        if len(group) != 1:
            raise ValueError(f"Expected one characteristics row for {key!r}; found {len(group)}.")
        lookup[tuple(str(part) for part in key)] = group.iloc[0]

    for sales_class in (SALES_CLASS_LARGE, SALES_CLASS_SMALL):
        for mwbe_class in (MWBE_CLASS, NON_MWBE_CLASS):
            for variable in REQUIRED_CHARACTERISTICS:
                key = (sales_class, mwbe_class, variable)
                if key not in lookup:
                    raise ValueError(f"Missing characteristics row: {key!r}")
                if pd.isna(lookup[key]["mean"]):
                    raise ValueError(f"Missing mean for characteristics row: {key!r}")
    return lookup


def get_characteristic(lookup, sales_class, mwbe_class, variable):
    key = (sales_class, mwbe_class, variable)
    if key not in lookup:
        raise KeyError(f"No characteristics row found for {key!r}.")
    return lookup[key]


# -----------------------------------------------------------------------------
# Random draws and herd-size allocation
# -----------------------------------------------------------------------------
def probability(value: Any) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"Probability is not finite: {value}")
    return min(1.0, max(0.0, value))


def draw_boolean(rng: random.Random, mean: Any) -> bool:
    return rng.random() < probability(mean)


def nonnegative_normal(rng: random.Random, mean: float, sd: float) -> float:
    if sd < 0:
        raise ValueError("Normal-distribution standard deviation cannot be negative.")
    return max(0.0, rng.gauss(float(mean), float(sd)))


def nonnegative_integer_normal(rng, mean, sd) -> int:
    return int(nonnegative_normal(rng, mean, sd))


def allocate_herd_sizes(number_of_farms, total_cows, herd_probabilities, rng):
    """Sample herd-size proportions, then allocate exact integer county total.

    One cow is reserved for every farm. Remaining cows are apportioned in
    proportion to the initially sampled herd sizes using largest remainders.
    This guarantees positive integer herds and an exact county cow total.
    """
    if number_of_farms == 0:
        if total_cows != 0:
            raise ValueError("County has a positive cow inventory but zero farms.")
        return []
    if total_cows < number_of_farms:
        raise ValueError(
            f"Cannot distribute {total_cows} cows among {number_of_farms} farms "
            "while assigning at least one cow to each farm."
        )

    values = herd_probabilities["Herd_Size"].to_numpy(dtype=int)
    weights = herd_probabilities["Proportion"].to_numpy(dtype=float, copy=True)
    weights /= weights.sum()
    provisional = rng.choice(values, size=number_of_farms, replace=True, p=weights).astype(float)

    remaining_cows = total_cows - number_of_farms
    if remaining_cows == 0:
        return [1] * number_of_farms

    shares = remaining_cows * provisional / provisional.sum()
    whole = np.floor(shares).astype(int)
    remainders = shares - whole
    final = whole + 1
    leftover = total_cows - int(final.sum())
    if leftover:
        # Random tie-breaker prevents a systematic preference for low farm IDs.
        order = np.lexsort((rng.random(number_of_farms), -remainders))
        final[order[:leftover]] += 1

    result = final.astype(int).tolist()
    assert len(result) == number_of_farms and sum(result) == total_cows
    assert min(result) >= 1
    return result


# -----------------------------------------------------------------------------
# Statewide MWBE and county organic allocation
# -----------------------------------------------------------------------------
def assign_statewide_mwbe(farms, proportion, rng: random.Random) -> int:
    target = int(math.floor(proportion * len(farms) + 0.5))
    chosen = set(rng.sample(range(len(farms)), target))
    for index, farm in enumerate(farms):
        farm["mwbe"] = index in chosen
    return target


def apportion_with_capacities(total, weights, capacities, rng: random.Random):
    """Capped largest-remainder allocation of an integer total among groups."""
    if total < 0 or total > sum(capacities):
        raise ValueError("Requested allocation is outside the available capacities.")
    allocation = [0] * len(capacities)
    tie_break = [rng.random() for _ in capacities]
    remaining = total

    while remaining:
        active = [i for i, cap in enumerate(capacities) if allocation[i] < cap]
        if not active:
            raise AssertionError("Allocation exhausted group capacities prematurely.")
        active_weights = [max(0.0, float(weights[i])) for i in active]
        if sum(active_weights) <= 0:
            active_weights = [capacities[i] - allocation[i] for i in active]
        weight_sum = sum(active_weights)
        quotas = {
            i: remaining * active_weights[pos] / weight_sum
            for pos, i in enumerate(active)
        }

        added = 0
        for i in active:
            room = capacities[i] - allocation[i]
            amount = min(room, int(math.floor(quotas[i])))
            allocation[i] += amount
            added += amount
        remaining -= added
        if not remaining:
            break

        active = [i for i, cap in enumerate(capacities) if allocation[i] < cap]
        active.sort(key=lambda i: (
            -(quotas.get(i, 0.0) - math.floor(quotas.get(i, 0.0))), tie_break[i]
        ))
        for i in active:
            if not remaining:
                break
            allocation[i] += 1
            remaining -= 1

    return allocation


def allocate_organic_status(county_farms, organic_target, lookup, rng):
    """Allocate exact county organic total among the four sales/MWBE groups.

    Expected group organic counts (group size * its organic probability) are
    used as relative weights. The exact county total is then apportioned among
    groups subject to their available farm counts; farms within each group are
    selected randomly.
    """
    if not 0 <= organic_target <= len(county_farms):
        raise ValueError("County organic-farm target exceeds the possible range.")

    keys = [
        (SALES_CLASS_LARGE, MWBE_CLASS),
        (SALES_CLASS_LARGE, NON_MWBE_CLASS),
        (SALES_CLASS_SMALL, MWBE_CLASS),
        (SALES_CLASS_SMALL, NON_MWBE_CLASS),
    ]
    groups = {key: [] for key in keys}
    for farm in county_farms:
        key = (
            SALES_CLASS_LARGE if farm["herd_heads"] >= LARGE_HERD_THRESHOLD else SALES_CLASS_SMALL,
            MWBE_CLASS if farm["mwbe"] else NON_MWBE_CLASS,
        )
        groups[key].append(farm)

    capacities, weights = [], []
    for key in keys:
        n = len(groups[key])
        capacities.append(n)
        p = probability(get_characteristic(lookup, *key, "organic_farm")["mean"])
        weights.append(n * p)

    # If every group probability is zero but inventory requires organic farms,
    # use group population sizes as a neutral fallback rather than failing.
    if sum(weights) == 0 and organic_target:
        weights = [float(n) for n in capacities]

    group_counts = apportion_with_capacities(organic_target, weights, capacities, rng)
    for key, count in zip(keys, group_counts):
        group = groups[key]
        selected = set(rng.sample(range(len(group)), count))
        for index, farm in enumerate(group):
            farm["organic"] = index in selected

    assert sum(bool(farm["organic"]) for farm in county_farms) == organic_target
    return dict(zip(keys, group_counts))


# -----------------------------------------------------------------------------
# Agent record creation
# -----------------------------------------------------------------------------
def draw_continuous_characteristic(rng, lookup, sales_class, mwbe_class, variable,
                                   *, integer=False):
    row = get_characteristic(lookup, sales_class, mwbe_class, variable)
    mean, n, se = float(row["mean"]), float(row["total_n"]), float(row["se"])
    if not math.isfinite(mean) or not math.isfinite(n) or n < 0:
        raise ValueError(f"Invalid mean or total_n for characteristic {variable!r}.")
    if not math.isfinite(se) or se < 0:
        raise ValueError(f"Invalid standard error for characteristic {variable!r}.")
    sd = se * math.sqrt(n)  # Retains the original SD = SE * sqrt(total_n) assumption.
    if integer:
        return nonnegative_integer_normal(rng, mean, sd)
    return nonnegative_normal(rng, mean, sd)


def draw_boolean_characteristic(rng, lookup, sales_class, mwbe_class, variable):
    return draw_boolean(rng, get_characteristic(
        lookup, sales_class, mwbe_class, variable
    )["mean"])


def make_agent_template() -> dict[str, Any]:
    return {
        "sub_type": None,
        "local": None,
        "cash_initial": None,
        "max_inv": None,
        "margin_threshold": 0.2,
        "risk_tolerance": None,
        "commodity_types": ["beef_conv", "beef_org"],
        "inventory": {},
        "county": None,
        "mwbe": None,
        "max_change": 0.15,
        "total_acreage": None,
        "operated_acres": None,
        "cropland_harvested": None,
        "herd_heads": None,
        "beef_conv_cows": None,
        "beef_org_cows": None,
        "young": None,
        "beginning": None,
        "organic": None,
        "small_farm": None,
        "till": None,
        "tenure": None,
        "name": None,
        "production_cost": None,
        "input_stage": None,
        "output_stage": "live",
        "pos": None,
    }


def make_farm_record(farm, centroid, lookup, rng):
    herd = int(farm["herd_heads"])
    large = herd >= LARGE_HERD_THRESHOLD
    sales_class = SALES_CLASS_LARGE if large else SALES_CLASS_SMALL
    mwbe_class = MWBE_CLASS if farm["mwbe"] else NON_MWBE_CLASS
    organic = bool(farm["organic"])

    agent = make_agent_template()
    agent["name"] = farm["farm_id"]
    agent["county"] = farm["county_name"]
    agent["mwbe"] = bool(farm["mwbe"])
    agent["sub_type"] = "over_mil" if large else "under_mil"
    agent["small_farm"] = not large
    agent["herd_heads"] = herd
    agent["max_inv"] = herd
    agent["organic"] = organic
    agent["beef_org_cows"] = herd if organic else 0
    agent["beef_conv_cows"] = 0 if organic else herd

    agent["local"] = draw_boolean_characteristic(
        rng, lookup, sales_class, mwbe_class, "local_farm"
    )
    # Cash is a nonnegative integer, rounded to the nearest whole dollar.
    agent["cash_initial"] = int(round(draw_continuous_characteristic(
        rng, lookup, sales_class, mwbe_class, "infi"
    )))
    agent["operated_acres"] = draw_continuous_characteristic(
        rng, lookup, sales_class, mwbe_class, "operated_acres", integer=True
    )
    if agent["operated_acres"] > 5:
        agent["total_acreage"] = agent["operated_acres"]
    else:
        agent["total_acreage"] = 5
    agent["cropland_harvested"] = draw_continuous_characteristic(
        rng, lookup, sales_class, mwbe_class, "cropland_harvested_acres", integer=True
    )
    agent["young"] = draw_boolean_characteristic(
        rng, lookup, sales_class, mwbe_class, "young"
    )
    agent["beginning"] = draw_boolean_characteristic(
        rng, lookup, sales_class, mwbe_class, "beginning"
    )

    no_till = get_characteristic(
        lookup, sales_class, mwbe_class, "no_till_acres_pct"
    )["mean"]
    reduced_till = get_characteristic(
        lookup, sales_class, mwbe_class, "reduced_till_acres_pct"
    )["mean"]
    if draw_boolean(rng, no_till):
        agent["till"] = 3
    elif draw_boolean(rng, reduced_till):
        agent["till"] = 2
    else:
        agent["till"] = 1

    agent["tenure"] = draw_boolean_characteristic(
        rng, lookup, sales_class, mwbe_class, "owns_morethan50pct"
    )
    agent["risk_tolerance"] = rng.randint(
        MIN_RISK_TOLERANCE, MAX_RISK_TOLERANCE
    ) / 100.0
    agent["production_cost"] = [
        nonnegative_normal(rng, BEEF_CONV_PRODUCTION_COST_MEAN,
                          BEEF_CONV_PRODUCTION_COST_SD),
        nonnegative_normal(rng, BEEF_ORG_PRODUCTION_COST_MEAN,
                          BEEF_ORG_PRODUCTION_COST_SD),
    ]

    lat = float(centroid.county_centroid_lat)
    lon = float(centroid.county_centroid_lon)
    agent["pos"] = [
        lat + rng.uniform(-JITTER_DEG, JITTER_DEG),
        lon + rng.uniform(-JITTER_DEG, JITTER_DEG),
    ]
    return agent


# -----------------------------------------------------------------------------
# Population generation and audit
# -----------------------------------------------------------------------------
def generate_population(counties, lookup, herd_probabilities, centroid_lookup,
                        py_rng, np_rng):
    farms = []
    county_farms = {}
    targets = {}
    next_farm_number = 1

    # First establish every farm and its county-constrained herd size.
    for county in counties.itertuples(index=False):
        fips = int(county.fips)
        name = str(county.county_name)
        n_farms = int(county.commercial_dairy_farms)
        n_cows = int(county.commercial_dairy_inventory)
        n_organic = int(county.organic_dairy_farms)
        if fips not in centroid_lookup:
            raise ValueError(f"No county centroid found for FIPS {fips} ({name}).")

        herd_sizes = allocate_herd_sizes(n_farms, n_cows, herd_probabilities, np_rng)
        local_farms = []
        for herd_size in herd_sizes:
            farm = {
                "farm_id": f"DairyFarm_{next_farm_number}",
                "fips": fips,
                "county_name": name,
                "herd_heads": int(herd_size),
                "mwbe": None,
                "organic": None,
            }
            next_farm_number += 1
            local_farms.append(farm)
            farms.append(farm)
        county_farms[fips] = local_farms
        targets[fips] = {
            "county": name, "farms": n_farms, "cows": n_cows,
            "organic": n_organic,
        }

    # Assign exactly 35% (rounded) of all statewide farms to MWBE.
    mwbe_target = assign_statewide_mwbe(farms, PROPORTION_MWBE, py_rng)

    # Allocate the exact organic-farm quota separately in each county.
    for fips, local_farms in county_farms.items():
        allocate_organic_status(
            local_farms, targets[fips]["organic"], lookup, py_rng
        )

    # Create the final agent records only after all constrained assignments.
    agents = {}
    for farm in farms:
        agents[farm["farm_id"]] = make_farm_record(
            farm, centroid_lookup[farm["fips"]], lookup, py_rng
        )

    # County-level audit and exact validation.
    audit_rows = []
    for fips, local_farms in county_farms.items():
        target = targets[fips]
        got_farms = len(local_farms)
        got_cows = sum(f["herd_heads"] for f in local_farms)
        got_organic = sum(bool(f["organic"]) for f in local_farms)
        got_mwbe = sum(bool(f["mwbe"]) for f in local_farms)
        if got_farms != target["farms"]:
            raise AssertionError(f"Farm-count mismatch in {target['county']}.")
        if got_cows != target["cows"]:
            raise AssertionError(f"Cow-count mismatch in {target['county']}.")
        if got_organic != target["organic"]:
            raise AssertionError(f"Organic-farm mismatch in {target['county']}.")
        audit_rows.append({
            "fips": fips,
            "county": target["county"],
            "target_farms": target["farms"],
            "generated_farms": got_farms,
            "target_cows": target["cows"],
            "generated_cows": got_cows,
            "target_organic_farms": target["organic"],
            "generated_organic_farms": got_organic,
            "generated_mwbe_farms": got_mwbe,
            "large_farms_300_plus": sum(
                f["herd_heads"] >= LARGE_HERD_THRESHOLD for f in local_farms
            ),
            "small_farms_under_300": sum(
                f["herd_heads"] < LARGE_HERD_THRESHOLD for f in local_farms
            ),
        })

    statewide_farms = len(farms)
    statewide_cows = sum(f["herd_heads"] for f in farms)
    statewide_organic = sum(bool(f["organic"]) for f in farms)
    statewide_mwbe = sum(bool(f["mwbe"]) for f in farms)
    target_farms = int(counties["commercial_dairy_farms"].sum())
    target_cows = int(counties["commercial_dairy_inventory"].sum())
    target_organic = int(counties["organic_dairy_farms"].sum())

    if statewide_farms != target_farms:
        raise AssertionError("Statewide farm total does not match county inventory.")
    if statewide_cows != target_cows:
        raise AssertionError("Statewide cow total does not match county inventory.")
    if statewide_organic != target_organic:
        raise AssertionError("Statewide organic total does not match county inventory.")
    if statewide_mwbe != mwbe_target:
        raise AssertionError("Statewide MWBE total does not match its target.")

    for farm_id, record in agents.items():
        if not isinstance(record["cash_initial"], int) or record["cash_initial"] < 0:
            raise AssertionError(f"{farm_id}: cash_initial must be a nonnegative integer.")
        if record["beef_conv_cows"] + record["beef_org_cows"] != record["herd_heads"]:
            raise AssertionError(f"{farm_id}: cow-type totals do not equal herd_heads.")

    audit = pd.DataFrame(audit_rows)
    audit.loc[len(audit)] = {
        "fips": "STATEWIDE",
        "county": "STATEWIDE",
        "target_farms": target_farms,
        "generated_farms": statewide_farms,
        "target_cows": target_cows,
        "generated_cows": statewide_cows,
        "target_organic_farms": target_organic,
        "generated_organic_farms": statewide_organic,
        "generated_mwbe_farms": statewide_mwbe,
        "large_farms_300_plus": sum(f["herd_heads"] >= LARGE_HERD_THRESHOLD for f in farms),
        "small_farms_under_300": sum(f["herd_heads"] < LARGE_HERD_THRESHOLD for f in farms),
    }

    print("\nPopulation totals validated:")
    print(f"  Farms:   {statewide_farms:,}")
    print(f"  Cows:    {statewide_cows:,}")
    print(f"  Organic: {statewide_organic:,}")
    print(f"  MWBE:    {statewide_mwbe:,} ({statewide_mwbe / statewide_farms:.1%})")
    return {"dairy_farm": agents}, audit


def main():
    py_rng = random.Random(RANDOM_SEED)
    np_rng = np.random.default_rng(RANDOM_SEED)
    counties, characteristics, herd_probabilities, centroids = load_inputs()
    counties, characteristics, herd_probabilities, centroid_lookup = prepare_inputs(
        counties, characteristics, herd_probabilities, centroids
    )
    lookup = build_characteristic_lookup(characteristics)
    output_data, audit = generate_population(
        counties, lookup, herd_probabilities, centroid_lookup, py_rng, np_rng
    )

    # Write only after all county and statewide validations pass.
    DATA_DIR.mkdir(parents=True, exist_ok=True)
    with OUTPUT_FILE.open("w", encoding="utf-8") as stream:
        json.dump(output_data, stream, indent=4, ensure_ascii=True)
        stream.write("\n")
    audit.to_csv(AUDIT_FILE, index=False)
    print(f"\nJSON written to: {OUTPUT_FILE}")
    print(f"County audit written to: {AUDIT_FILE}")


if __name__ == "__main__":
    main()
