#!/usr/bin/env python3
"""Compare fortimas DD conversion with IMAS-Python's convert_ids.

    imas_convert.py [IDS ...]

For each IDS (default: all in both DD 3.42.2 and 4.1.1) and each direction,
IMAS-Python fills the IDS with random data consistent with its coordinates and
converts it with `imas.convert_ids`. fortimas converts the same content with
`fortimas.convert`. Every value, every array-of-structures size and the set of
filled leaves must agree.

The Data Dictionaries come from FORTIMAS_DD_DIR (3.39.0, 3.41.0, 3.42.2, 4.1.1 and the
identifiers directory, see tools/fetch-dd). IMAS-Python runs from
FORTIMAS_IMAS_PYTHON. Without either the test is skipped (exit code 77).
"""

import logging
import os
import random
import re
import sys

try:
    import imas
except ImportError:
    oracle = os.environ.get("FORTIMAS_IMAS_PYTHON", "")
    if not oracle or os.path.realpath(oracle) == os.path.realpath(sys.executable):
        print("FORTIMAS_IMAS_PYTHON not set, DD conversion not checked")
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
from imas.util import tree_iter

import fortimas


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


def to_fortimas(ids, dd):
    out = fortimas.IDS(dd, ids.metadata.name)
    for n in arrays(ids):
        out.resize(fortimas_path(n), len(n))
    for n in tree_iter(ids):
        out[fortimas_path(n)] = n.value
    return out


def differences(ref, got):
    bad = []
    for n in tree_iter(ref):
        if not same(n.value, got[fortimas_path(n)]):
            bad.append(f"value {fortimas_path(n)}")
    for n in arrays(ref):
        if got.count(fortimas_path(n)) != len(n):
            bad.append(f"size {fortimas_path(n)}")
    extra = set(got.filled()) - {fortimas_path(n) for n in tree_iter(ref)}
    bad.extend(f"extra {p}" for p in sorted(extra))
    return bad


def main():
    directory = os.environ.get("FORTIMAS_DD_DIR", "")
    if not directory:
        print("FORTIMAS_DD_DIR not set, DD conversion not checked")
        sys.exit(77)
    logging.getLogger("imas").setLevel(logging.ERROR)
    dd = {v: fortimas.DataDictionary(os.path.join(directory, v + ".xml"))
          for v in ("3.39.0", "3.41.0", "3.42.2", "4.1.1")}
    factory = {v: imas.IDSFactory(v) for v in ("3.42.2", "4.1.1")}
    identifiers = os.path.join(directory, "identifiers")
    seed = int(os.environ.get("FORTIMAS_TEST_SEED", "1"))
    random.seed(seed)
    np.random.seed(seed)
    failed = 0
    for source, target in (("3.42.2", "4.1.1"), ("4.1.1", "3.42.2")):
        checked = 0
        for name in sys.argv[1:] or factory[source].ids_names():
            if name not in factory[target].ids_names():
                continue
            ids = factory[source].new(name)
            try:
                fill_consistent(ids)
            except BaseException as e:  # pytest.skip for IDSs the helper cannot fill
                if type(e).__name__ == "Skipped":
                    continue
                raise
            ref = imas.convert_ids(ids, target)
            got = fortimas.convert(to_fortimas(ids, dd[source]), dd[target],
                                   bridge=dd["3.41.0"], identifier_dir=identifiers)
            bad = differences(ref, got)
            checked += 1
            if bad:
                failed += 1
                print(f"{source} -> {target} {name}: {len(bad)} differences, first {bad[:3]}")
        print(f"{source} -> {target}: {checked} conversions compared")
    # a magnetic axis without psi_boundary: IMAS-Python compares with the empty value
    ids = factory["3.42.2"].new("equilibrium")
    ids.ids_properties.homogeneous_time = 1
    ids.time = [0.0]
    ids.time_slice.resize(1)
    ids.time_slice[0].global_quantities.psi_axis = 1.5
    bad = differences(imas.convert_ids(ids, "4.1.1"),
                      fortimas.convert(to_fortimas(ids, dd["3.42.2"]), dd["4.1.1"], bridge=dd["3.41.0"],
                                       identifier_dir=identifiers))
    if bad:
        failed += 1
        print(f"equilibrium without psi_boundary: {bad}")
    bad = pulse_schedule_3to4(dd, identifiers)
    if bad:
        failed += 1
        print(f"pulse_schedule 3.39.0 -> 4.1.1 with heterogeneous time: {bad}")
    sys.exit(1 if failed else 0)


def pulse_schedule_3to4(dd, identifiers):
    """DD < 3.40 pulse_schedule with its own time base per signal, resampled to one per structure."""
    ps = imas.IDSFactory("3.39.0").new("pulse_schedule")
    ps.ids_properties.homogeneous_time = 0
    ps.flux_control.i_plasma.reference.time = [0.0, 1.0, 2.0]
    ps.flux_control.i_plasma.reference.data = [1.0, 2.0, 4.0]
    ps.flux_control.loop_voltage.reference.time = [0.5, 3.0]
    ps.flux_control.loop_voltage.reference.data = [5.0, 6.0]
    ps.ec.mode.time = [0.0, 2.5]
    ps.ec.mode.data = [1, 2]
    ps.ec.launcher.resize(2)
    for k, launcher in enumerate(ps.ec.launcher):
        launcher.power.reference.time = [0.25 * k, 1.5, 4.0]
        launcher.power.reference.data = [1e6, 2e6 + k, 0.0]
    ps.event.resize(1)
    ps.event[0].time_stamp = 1.25
    ref = imas.convert_ids(ps, "4.1.1")
    got = fortimas.convert(to_fortimas(ps, dd["3.39.0"]), dd["4.1.1"], bridge=dd["3.41.0"],
                           identifier_dir=identifiers)
    return differences(ref, got)


if __name__ == "__main__":
    main()
