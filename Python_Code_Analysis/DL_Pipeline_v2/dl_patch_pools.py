"""
dl_patch_pools.py

Factorial split/data resolver -- the single place the field-anchored split and
the directory-aware leakage guards live (plan Decisions 4.5-4.6).

v4 (2026-12-16): TEST is no longer drawn per seed. It is the frozen,
region-stratified HUC12 set `test_hucs_v4` copied from NYS_Wetlands_Prod
(dl_experiment_config.SPLIT_FILE), identical for every config, mode and seed.
Seeds shuffle the remaining field HUC12s and send whole HUC12s to val until val
holds ~15/85 of the train/val patches -- the same rule as
NYS_Wetlands_Prod/prod/prod_split.resolve_split, so on identical patches the
field train/val lists match Prod's for the same seed. Given a config
name and a seed it returns concrete (train, val, test) file lists; the preflight
imports the same function so preflight and training agree by construction.

Two hard rules the whole experiment rests on:
  1. TEST is ALWAYS field: `R_Patches` at the seed's held-out field footprints,
     regardless of config or classification mode. Every config/mode is scored on
     the same gold-standard field pixels.
  2. No test footprint may reach any config's train/val pool. This is asserted
     before the lists are returned (`_assert_no_leakage`), so a resolver bug
     surfaces as an error, never as a silently inflated score.

Leakage regimes (LEAKAGE_GUARD in dl_experiment_config.py; --leakage-guard here):
  * "huc12" (DEFAULT / headline) -- whole watersheds are held out for test, and
    NO config trains in a test HUC12. Under this regime
    `nwiextra`'s pool is a clean SUPERSET of `nwi`'s, so the 1x-vs-2x quantity
    contrast isolates data volume alone. Guards soft spatial autocorrelation.
  * "coord" (sensitivity run) -- same frozen test patches and same field/NWI-twin
    train/val as huc12 (v4: the field anchor is always the HUC12 split), but the
    NWIextra-family patches that fall INSIDE test HUC12s are no longer dropped:
    they are footprint-disjoint from field (a design invariant the preflight
    enforces), so only exact test footprints are held out. They are split
    train/val by seeded shuffle. This isolates the cost of the HUC12 buffer.

File lists are classification-mode-invariant (binary is a downstream label remap,
not a different patch set), so `resolve_pools` takes no mode argument.

Directory identity helpers (field_key / nwi_field_twin / huc12_of) and the config
-> (patch_dirs, pool_rule) registry all come from dl_experiment_config.py; this
module never re-derives them.
"""

from __future__ import annotations

import argparse
import json
import random
from pathlib import Path
from typing import Dict, List, Tuple

import dl_experiment_config as X

# Repo-relative data root: .../Python_Code_Analysis/DL_Pipeline_v2/ -> repo/Data/Training_Data
_REPO_ROOT = Path(__file__).resolve().parents[2]
DEFAULT_DATA_ROOT = _REPO_ROOT / "Data" / "Training_Data"

# Val's share of the (train+val) remainder. Field val is sized by PATCHES to this
# share (prod_split._val_by_patches); the non-field HUC12s and the coord-regime
# extras, which have no field partition to inherit, use it as a HUC/patch share.
_VAL_OF_TRAINVAL = 0.15 / 0.85


# --- filesystem ---------------------------------------------------------------

def _list_dir(data_root: Path, dirname: str) -> List[Path]:
    """Sorted *.tif in one patch directory; error if missing/empty."""
    d = data_root / dirname
    if not d.is_dir():
        raise FileNotFoundError(f"patch directory not found: {d}")
    files = sorted(d.glob("*.tif"))
    if not files:
        raise ValueError(f"no .tif patches in {d}")
    return files


# --- the frozen test split + per-seed field train/val (the anchor) ------------

def load_test_hucs(split_file: Path | str = X.SPLIT_FILE) -> set:
    """The frozen test HUC12s (test_hucs_v4) as a set of 12-digit strings."""
    split_file = Path(split_file)
    if not split_file.exists():
        raise FileNotFoundError(f"split file not found: {split_file} (copy it from "
                                f"NYS_Wetlands_Prod/splits/; see factorial_experiment/splits/SOURCE.sha256)")
    return set(json.loads(split_file.read_text())["test_hucs"])


def _val_by_patches(rest_hucs: List[str], n_patch: Dict[str, int]) -> set:
    """Copied from NYS_Wetlands_Prod prod_split._val_by_patches (keep identical).

    Walk the seed-shuffled HUC12s, adding each one that keeps val within the
    patch target, so train keeps (almost) the same patch count across seeds.
    """
    target = round(sum(n_patch[u] for u in rest_hucs) * _VAL_OF_TRAINVAL)
    val, total = set(), 0
    for u in rest_hucs:
        if total + n_patch[u] <= target:
            val.add(u)
            total += n_patch[u]
    if not val:
        val.add(min(rest_hucs, key=lambda u: (n_patch[u], u)))
    return val


def field_huc_split(
    data_root: Path, seed: int, split_file: Path | str = X.SPLIT_FILE,
) -> Tuple[List[str], List[str], List[str]]:
    """(train, val, test) HUC12 lists for one seed.

    Test = the frozen split file's HUC12s (seed-invariant). The remaining field
    HUC12s are shuffled by `seed` and whole HUC12s go to val until it holds
    ~15/85 of the train/val patches -- prod_split.resolve_split's rule for
    stratified ("val_by": "patches") split files. Raises if no field patch falls
    in a test HUC12 (wrong patch dir or split file).
    """
    files = _list_dir(data_root, X.FIELD_TEST_DIR)
    test_hucs = load_test_hucs(split_file)
    n_patch: Dict[str, int] = {}
    for f in files:
        n_patch[X.huc12_of(f)] = n_patch.get(X.huc12_of(f), 0) + 1
    present_test = test_hucs & set(n_patch)
    if not present_test:
        raise ValueError(f"no field patch falls in the {len(test_hucs)} test HUC12s of "
                         f"{Path(split_file).name} -- wrong patch dir or split file?")
    rest = sorted(set(n_patch) - test_hucs)
    random.Random(seed).shuffle(rest)
    val = _val_by_patches(rest, n_patch)
    train = [u for u in rest if u not in val]
    return sorted(train), sorted(val), sorted(test_hucs)


# --- pool resolution ----------------------------------------------------------

def _huc_partition(files: List[Path], train_hucs: set, val_hucs: set) -> Tuple[List[Path], List[Path]]:
    """Split files into (train, val) by their HUC12 membership; test HUCs drop out."""
    tr = [f for f in files if X.huc12_of(f) in train_hucs]
    va = [f for f in files if X.huc12_of(f) in val_hucs]
    return tr, va


def _outside_huc_trainval(
    files: List[Path], field_hucs: set, seed: int
) -> Tuple[List[Path], List[Path]]:
    """Split files whose HUC12 holds NO field patch into (train, val) by whole HUC12.

    huc12 regime only. R_Patches_NWIextra10 reaches 42 HUC12s beyond the field's
    47; the field split never assigns those, so _huc_partition alone would drop
    them silently. They can't touch a test HUC12 (test HUC12s are field HUC12s),
    so they go to train/val, split at HUC level like everything else in the
    regime, ~82/18 to mirror the 70/15 field ratio. Applied to the NWI pools of
    the extra_pool (nwiextra/nwiextra10) and hybrid_union (nwifield/nwifield10)
    rules, never to field patches. A no-op for the 8 original v3 configs: their
    dirs lie entirely inside field HUC12s, so `outside` is empty.
    """
    outside = [f for f in files if X.huc12_of(f) not in field_hucs]
    hucs = sorted({X.huc12_of(f) for f in outside})
    random.Random(seed + 202).shuffle(hucs)
    cut = int(round(len(hucs) * (1.0 - _VAL_OF_TRAINVAL)))
    tr_h, va_h = set(hucs[:cut]), set(hucs[cut:])
    return ([f for f in outside if X.huc12_of(f) in tr_h],
            [f for f in outside if X.huc12_of(f) in va_h])


def _seeded_trainval(files: List[Path], seed: int) -> Tuple[List[Path], List[Path]]:
    """Assign footprint-disjoint 'extra' files to (train, val) by seeded shuffle.

    Used only in the coord regime for R_Patches_NWIextra, which has no field
    partition to inherit (new ground). ~82/18 mirrors the 70/15 whole-set ratio.
    """
    shuffled = sorted(files, key=lambda f: f.name)
    random.Random(seed + 101).shuffle(shuffled)
    cut = int(len(shuffled) * (1.0 - _VAL_OF_TRAINVAL))
    return shuffled[:cut], shuffled[cut:]


def resolve_pools(
    config: str,
    seed: int,
    leakage_guard: str = X.LEAKAGE_GUARD,
    data_root: Path | str = DEFAULT_DATA_ROOT,
    split_file: Path | str = X.SPLIT_FILE,
) -> Tuple[List[Path], List[Path], List[Path]]:
    """Return (train_files, val_files, test_files) for one config + seed.

    TEST is always field (R_Patches) in the frozen test HUC12s. TRAIN/VAL
    come from the config's label directory(ies) filtered by the source-appropriate
    guard (plan 4.6). Mode-invariant. Raises on any test->train/val leakage.
    """
    data_root = Path(data_root)
    if leakage_guard not in ("huc12", "coord"):
        raise ValueError(f"leakage_guard must be 'huc12' or 'coord', got {leakage_guard!r}")
    X.get_config(config)  # validates name
    rule = X.config_pool_rule(config)

    train_hucs, val_hucs, test_hucs = (set(x) for x in field_huc_split(data_root, seed, split_file))
    field = _list_dir(data_root, X.FIELD_TEST_DIR)
    test = [f for f in field if X.huc12_of(f) in test_hucs]
    known_hucs = train_hucs | val_hucs | test_hucs

    def _extras(files: List[Path]) -> Tuple[List[Path], List[Path]]:
        """Train/val for NWI-family files: inherit the field HUC12 partition;
        HUC12s with no field patch go to train/val by whole HUC12; under `coord`
        the NWIextra-family files inside test HUC12s are kept (seeded split)."""
        tr, va = _huc_partition(files, train_hucs, val_hucs)
        otr, ova = _outside_huc_trainval(files, known_hucs, seed)
        tr, va = tr + otr, va + ova
        if leakage_guard == "coord":
            inside = [f for f in files if X.huc12_of(f) in test_hucs and X.is_nwiextra_file(f)]
            ctr, cva = _seeded_trainval(inside, seed)
            tr, va = tr + ctr, va + cva
        return tr, va

    if rule in ("anchored", "degrade"):            # fld_*, flddeg
        # flddeg returns the same FIELD files as anchored; the seeded
        # wetland->UPL relabel is applied downstream (dl_degrade_labels.py),
        # train/val only -- test stays undegraded field.
        train, val = _huc_partition(field, train_hucs, val_hucs)
    elif rule == "paired":                          # nwi: twins of field train/val
        nwi = _list_dir(data_root, "R_Patches_NWI")
        train, val = _huc_partition(nwi, train_hucs, val_hucs)
    elif rule == "extra_pool":                      # nwiextra(10): NWI U NWIextra dir(s)
        pool = [f for d in X.config_patch_dirs(config) for f in _list_dir(data_root, d)]
        train, val = _extras(pool)
    elif rule == "hybrid_union":                    # nwifield(10): field U NWIextra dir(s)
        # Extras = every non-field dir in the config (R_Patches_NWI is never
        # listed: its footprints are field twins).
        extra = [f for d in X.config_patch_dirs(config) if d != X.FIELD_TEST_DIR
                 for f in _list_dir(data_root, d)]
        ftr, fva = _huc_partition(field, train_hucs, val_hucs)
        etr, eva = _extras(extra)
        train, val = ftr + etr, fva + eva
    else:
        raise ValueError(f"unknown pool_rule {rule!r} for config {config!r}")

    _assert_no_leakage(config, seed, leakage_guard, train, val, test, data_root)
    return sorted(train, key=lambda f: f.name), sorted(val, key=lambda f: f.name), test


# --- safety net ---------------------------------------------------------------

def _assert_no_leakage(
    config: str, seed: int, guard: str,
    train: List[Path], val: List[Path], test: List[Path], data_root: Path,
) -> None:
    """Hard-fail if any test footprint reaches train/val (the 4.5 headline gate).

    huc12: no train/val patch may share a HUC12 with a test patch.
    coord:  no train/val patch may map to a test FOOTPRINT -- field basename for
            field patches, the field twin for NWI patches. NWIextra cannot collide
            (footprint-disjoint invariant), so it is exempt from the twin check.
    """
    if guard == "huc12":
        test_hucs = {X.huc12_of(f) for f in test}
        bad = [f.name for f in (train + val) if X.huc12_of(f) in test_hucs]
        if bad:
            raise AssertionError(
                f"[{config} seed{seed} huc12] {len(bad)} train/val patches in a test HUC12, "
                f"e.g. {bad[:3]}")
    else:
        test_fp = {X.field_key(f) for f in test}
        def footprint(f: Path) -> str | None:
            if X.is_nwiextra_file(f):
                return None  # disjoint from field by construction
            return X.nwi_field_twin(f) if f.parent.name == "R_Patches_NWI" else X.field_key(f)
        bad = [f.name for f in (train + val) if footprint(f) in test_fp]
        if bad:
            raise AssertionError(
                f"[{config} seed{seed} coord] {len(bad)} train/val patches share a test footprint, "
                f"e.g. {bad[:3]}")


# --- CLI (inspection / preflight aid) -----------------------------------------

def _summary(config: str, seed: int, guard: str, data_root: Path) -> Dict[str, int]:
    tr, va, te = resolve_pools(config, seed, leakage_guard=guard, data_root=data_root)
    return {"train": len(tr), "val": len(va), "test": len(te), "total": len(tr) + len(va) + len(te)}


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description="Resolve factorial-v2 train/val/test pools for a config+seed")
    ap.add_argument("--config", help="config name (default: all configs)")
    ap.add_argument("--seed", type=int, default=0)
    ap.add_argument("--leakage-guard", default=X.LEAKAGE_GUARD, choices=["huc12", "coord"])
    ap.add_argument("--data-root", default=str(DEFAULT_DATA_ROOT))
    ap.add_argument("--list-files", action="store_true", help="print resolved file names, not just counts")
    args = ap.parse_args()

    root = Path(args.data_root)
    configs = [args.config] if args.config else list(X.CONFIGS)
    print(f"data_root={root}  seed={args.seed}  leakage_guard={args.leakage_guard}\n")
    print(f"{'config':26s} {'train':>6s} {'val':>5s} {'test':>5s} {'total':>6s}  leakage")
    for name in configs:
        s = _summary(name, args.seed, args.leakage_guard, root)  # raises if leakage
        print(f"{name:26s} {s['train']:6d} {s['val']:5d} {s['test']:5d} {s['total']:6d}  OK")
    if args.list_files and args.config:
        tr, va, te = resolve_pools(args.config, args.seed, leakage_guard=args.leakage_guard, data_root=root)
        for label, lst in (("TRAIN", tr), ("VAL", va), ("TEST", te)):
            print(f"\n--- {label} ({len(lst)}) ---")
            for f in lst:
                print(f"  {f.name}")
