#!/usr/bin/env python3
"""Exchange IMAS Access Layer HDF5 data entries between IMAS-Core and fortimas.

    imas_al.py OUTDIR [IDS ...]

For each released Data Dictionary in FORTIMAS_DD_DIR and each IDS (default: all),
IMAS-Python fills the IDS with random data consistent with its coordinates, then

1. IMAS-Core writes the entry (`imas:hdf5`), fortimas reads it: every filled value,
   every array-of-structures size and the set of filled leaves must match,
2. fortimas writes the same content, IMAS-Core reads it: `idsdiff` must find no
   difference apart from `ids_properties/version_put`, which names the writer.

Finally IMAS-Core appends a time slice (`put_slice`) to an entry that fortimas
wrote, and both read the extended entry back.

IMAS-Python and imas-core run from FORTIMAS_IMAS_PYTHON. Without it the test is
skipped (exit code 77).
"""

import logging
import os
import re
import shutil
import sys

try:
    import imas
    import imas_core  # noqa: F401
except ImportError:
    oracle = os.environ.get("FORTIMAS_IMAS_PYTHON", "")
    if not oracle or os.path.realpath(oracle) == os.path.realpath(sys.executable):
        print("FORTIMAS_IMAS_PYTHON not set, Access Layer HDF5 exchange not checked")
        sys.exit(77)
    os.execv(oracle, [oracle, *sys.argv])

import numpy as np

try:
    import pytest  # noqa: F401  (IMAS-Python's fill helpers import it for pytest.skip)
except ImportError:
    import types

    class Skipped(Exception):
        pass

    def _skip(reason):
        raise Skipped(reason)

    sys.modules["pytest"] = types.SimpleNamespace(skip=_skip)

from imas.ids_struct_array import IDSStructArray
from imas.test.test_helpers import fill_consistent
from imas.util import idsdiffgen, tree_iter

import fortimas

VERSIONS = ["3.42.2", "4.1.1"]


def fortimas_path(node):
    """IMAS-Python path `a[1]/b` (from 0) as fortimas path `a(2)/b` (from 1)."""
    return re.sub(r"\[(\d+)\]", lambda m: f"({int(m.group(1)) + 1})", node._path)


def same(a, b):
    a, b = np.asarray(a), np.asarray(b)
    if a.shape != b.shape:
        return False
    if a.dtype.kind in "USO" or b.dtype.kind in "USO":
        return a.tolist() == b.tolist()
    return np.array_equal(a, b)


def arrays(ids):
    for n in tree_iter(ids, leaf_only=False, visit_empty=True):
        if isinstance(n, IDSStructArray) and len(n) > 0:
            yield n


def fresh(directory):
    shutil.rmtree(directory, ignore_errors=True)
    os.makedirs(directory)
    return directory


def check(dd, factory, name, outdir):
    src = factory.new(name)
    try:
        fill_consistent(src)
    except BaseException as e:  # pytest.skip for IDSs the helper cannot fill
        if type(e).__name__ == "Skipped":
            return None
        raise
    bad = []
    first = fresh(os.path.join(outdir, f"{name}-{dd.version}-imas"))
    with imas.DBEntry(f"imas:hdf5?path={first}", "w", dd_version=dd.version) as db:
        db.put(src)
    got = fortimas.read_al(first, dd, name)
    for n in tree_iter(src):
        if not same(n.value, got[fortimas_path(n)]):
            bad.append(f"value {fortimas_path(n)}")
    for n in arrays(src):
        if got.count(fortimas_path(n)) != len(n):
            bad.append(f"size {fortimas_path(n)}")
    extra = set(got.filled()) - {fortimas_path(n) for n in tree_iter(src)}
    bad.extend(f"extra {p}" for p in sorted(extra))

    ids = fortimas.IDS(dd, name)
    for n in arrays(src):
        ids.resize(fortimas_path(n), len(n))
    for n in tree_iter(src):
        ids[fortimas_path(n)] = n.value
    second = fresh(os.path.join(outdir, f"{name}-{dd.version}-fortimas"))
    fortimas.write_al(second, [ids])
    with imas.DBEntry(f"imas:hdf5?path={second}", "r", dd_version=dd.version) as db:
        back = db.get(name, autoconvert=False)
    for path, _, _ in idsdiffgen(src, back):
        if "version_put" not in path:
            bad.append(f"idsdiff {path}")
    return bad


def main():
    outdir, names = sys.argv[1], sys.argv[2:]
    directory = os.environ.get("FORTIMAS_DD_DIR", "")
    if not directory:
        print("FORTIMAS_DD_DIR not set, Access Layer HDF5 exchange not checked")
        sys.exit(77)
    # fill_consistent data need not pass IMAS-Python's coordinate validation on put
    os.environ["IMAS_AL_DISABLE_VALIDATE"] = "1"
    logging.getLogger("imas").setLevel(logging.ERROR)
    os.makedirs(outdir, exist_ok=True)
    np.random.seed(1)
    failed = 0
    for version in VERSIONS:
        dd = fortimas.DataDictionary(os.path.join(directory, version + ".xml"))
        factory = imas.IDSFactory(version)
        checked = 0
        for name in names or factory.ids_names():
            bad = check(dd, factory, name, outdir)
            if bad is None:
                continue
            checked += 1
            if bad:
                failed += 1
                print(f"{version} {name}: {len(bad)} differences, first {bad[:3]}")
        print(f"{version}: {checked} IDSs exchanged")
        bad = append_slice(dd, os.path.join(outdir, f"slice-{version}"))
        if bad:
            failed += 1
            print(f"{version} put_slice on a fortimas entry: {bad}")
    sys.exit(1 if failed else 0)


def append_slice(dd, directory):
    """IMAS-Core put_slice extends the datasets of a fortimas entry."""
    cp = fortimas.IDS(dd, "core_profiles")
    cp["ids_properties/homogeneous_time"] = 1
    cp["time"] = [0.0]
    cp["profiles_1d(1)/time"] = 0.0
    cp["profiles_1d(1)/grid/rho_tor_norm"] = np.linspace(0.0, 1.0, 5)
    fortimas.write_al(fresh(directory), [cp])
    with imas.DBEntry(f"imas:hdf5?path={directory}", "a", dd_version=dd.version) as db:
        ids = db.get("core_profiles")
        ids.time = [1.0]
        ids.profiles_1d[0].time = 1.0
        ids.profiles_1d[0].grid.rho_tor_norm = np.linspace(0.0, 1.0, 7)
        db.put_slice(ids)
    with imas.DBEntry(f"imas:hdf5?path={directory}", "r", dd_version=dd.version) as db:
        ids = db.get("core_profiles")
    bad = []
    if list(ids.time) != [0.0, 1.0]:
        bad.append(f"IMAS-Core time {list(ids.time)}")
    if [len(p.grid.rho_tor_norm) for p in ids.profiles_1d] != [5, 7]:
        bad.append("IMAS-Core profiles_1d sizes")
    back = fortimas.read_al(directory, dd, "core_profiles")
    if list(back["time"]) != [0.0, 1.0] or back.count("profiles_1d") != 2:
        bad.append("fortimas read of the extended entry")
    elif not np.array_equal(back["profiles_1d(2)/grid/rho_tor_norm"], np.linspace(0.0, 1.0, 7)):
        bad.append("fortimas values of the appended slice")
    return bad


if __name__ == "__main__":
    main()
