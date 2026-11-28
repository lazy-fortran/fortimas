#!/usr/bin/env python3
"""Exchange IMAS netCDF files between IMAS-Python and fortimas in both directions.

    imas_interop.py OUTDIR [IDS ...]

For each released Data Dictionary in FORTIMAS_DD_DIR and each IDS (default: all),
IMAS-Python fills the IDS with random data consistent with its coordinates, then

1. IMAS-Python writes the file, fortimas reads it: every filled value and every
   array-of-structures size must match,
2. fortimas writes the same content, IMAS-Python reads it: `idsdiff` must find no
   difference apart from `ids_properties/version_put`, which names the writer.

IMAS-Python runs from FORTIMAS_IMAS_PYTHON, an interpreter with imas-python
installed. Without it the test is skipped (exit code 77).
"""

import os
import re
import sys

try:
    import imas
except ImportError:
    oracle = os.environ.get("FORTIMAS_IMAS_PYTHON", "")
    if not oracle or os.path.realpath(oracle) == os.path.realpath(sys.executable):
        print("FORTIMAS_IMAS_PYTHON not set, IMAS-Python interoperability not checked")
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


def check(dd, factory, name, outdir):
    src = factory.new(name)
    try:
        fill_consistent(src)
    except BaseException as e:  # pytest.skip for IDSs the helper cannot fill
        if type(e).__name__ == "Skipped":
            return None
        raise
    bad = []
    first = os.path.join(outdir, f"{name}-{dd.version}-imas.nc")
    with imas.DBEntry(first, "w", dd_version=dd.version) as db:
        db.put(src)
    got = fortimas.read_netcdf(first, dd, name)
    for n in tree_iter(src):
        if not same(n.value, got[fortimas_path(n)]):
            bad.append(f"value {fortimas_path(n)}")
    for n in arrays(src):
        if got.count(fortimas_path(n)) != len(n):
            bad.append(f"size {fortimas_path(n)}")

    ids = fortimas.IDS(dd, name)
    for n in arrays(src):
        ids.resize(fortimas_path(n), len(n))
    for n in tree_iter(src):
        ids[fortimas_path(n)] = n.value
    second = os.path.join(outdir, f"{name}-{dd.version}-fortimas.nc")
    fortimas.write_netcdf(second, [ids])
    with imas.DBEntry(second, "r", dd_version=dd.version) as db:
        back = db.get(name, autoconvert=False)
    for path, _, _ in idsdiffgen(src, back):
        if "version_put" not in path:
            bad.append(f"idsdiff {path}")
    return bad


def main():
    outdir, names = sys.argv[1], sys.argv[2:]
    directory = os.environ.get("FORTIMAS_DD_DIR", "")
    if not directory:
        print("FORTIMAS_DD_DIR not set, IMAS-Python interoperability not checked")
        sys.exit(77)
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
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
