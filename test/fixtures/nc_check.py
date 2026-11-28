#!/usr/bin/env python3
"""netCDF4-python view of the fortimas round-trip file."""

import subprocess
import sys

import netCDF4
import numpy as np


def check(condition, what):
    if not condition:
        raise SystemExit("check failed: " + what)


path = sys.argv[1]
subprocess.run(["ncdump", "-h", path], check=True, capture_output=True)
with netCDF4.Dataset(path) as ds:
    check(ds.Conventions == "IMAS" and ds.data_dictionary_version == "4.1.1", "global attributes")
    g = ds["core_profiles/0"]
    t = g["profiles_1d.electrons.temperature"]
    check(t.dimensions == ("time", "profiles_1d.grid.rho_tor_norm:i"), f"dimensions {t.dimensions}")
    check(t.shape == (3, 8), f"tensorized shape {t.shape}")
    shapes = g["profiles_1d.electrons.temperature:shape"][:]
    check(shapes.tolist() == [[6], [7], [8]], "ragged shapes")
    check("sparse" in t.ncattrs(), "sparse attribute")
    data = t[:]
    check(np.isclose(data[0, 0], 1000.0) and np.ma.is_masked(data[0, 7]), "fill outside the shape")
    names = g["profiles_1d.ion.name"][:]
    check(names[2, 2] == "T3" and names[0, 1] == "", "ion names")
    check(g["profiles_1d.ion:shape"][:].tolist() == [[1], [2], [3]], "ion counts")
    m = ds["mhd_linear/0"]
    v = m["time_slice.toroidal_mode.plasma.b_field_perturbed.coordinate1.real"]
    check(v.shape == (1, 1, 3, 2), f"mhd_linear shape {v.shape}")
    check(np.isclose(v[0, 0, 2, 1], 3.5), "mhd_linear value in DD order")
