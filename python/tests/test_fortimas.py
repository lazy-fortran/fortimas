"""Python bindings against FORTIMAS_DD_DIR/4.1.1.xml: round trip and netCDF4-python."""

import os
import sys
import tempfile
from pathlib import Path

import numpy as np

import fortimas


def main():
    directory = os.environ.get("FORTIMAS_DD_DIR")
    if not directory:
        print("FORTIMAS_DD_DIR not set, Python bindings not checked")
        sys.exit(77)
    dd = fortimas.DataDictionary(Path(directory) / "4.1.1.xml")
    assert dd.version == "4.1.1"
    assert dd.node("core_profiles", "profiles_1d(3)/grid/psi") == (fortimas.FLT, 1)
    assert dd.units("core_profiles", "profiles_1d/grid/psi") == "Wb"

    cp = fortimas.IDS(dd, "core_profiles")
    cp["ids_properties/homogeneous_time"] = 1
    cp["ids_properties/comment"] = "from Python"
    cp["time"] = [0.0, 1.0]
    for i in (1, 2):
        cp[f"profiles_1d({i})/grid/rho_tor_norm"] = np.linspace(0, 1, 4 + i)
        cp[f"profiles_1d({i})/ion(1)/name"] = "D"
    assert cp.count("profiles_1d") == 2
    assert "profiles_1d(2)/grid/rho_tor_norm" in cp
    try:
        cp["profiles_1d(1)/grid/rho_tor_norm"] = 1.0
    except fortimas.FortimasError as error:
        assert error.code == -4
    else:
        raise AssertionError("rank is not checked")

    ml = fortimas.IDS(dd, "mhd_linear")
    ml["ids_properties/homogeneous_time"] = 1
    ml["time"] = [0.5]
    field = np.arange(6.0).reshape(3, 2) + 1j * np.arange(6.0).reshape(3, 2)[::-1]
    ml["time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/real"] = field.real
    ml["time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/imaginary"] = field.imag

    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "python.nc"
        fortimas.write_netcdf(path, [cp, ml])
        back = fortimas.read_netcdf(path, dd, "core_profiles")
        assert back["ids_properties/comment"] == "from Python"
        assert np.array_equal(back["profiles_1d(2)/grid/rho_tor_norm"], np.linspace(0, 1, 6))
        assert back["profiles_1d(1)/ion(1)/name"] == "D"
        written = [p for p in cp.filled() if "version_put" not in p]
        assert [p for p in back.filled() if "version_put" not in p] == written
        ml2 = fortimas.read_netcdf(path, dd, "mhd_linear")
        re = ml2["time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/real"]
        assert re.shape == (3, 2) and np.array_equal(re, field.real)
        try:
            import netCDF4
        except ImportError:
            return
        with netCDF4.Dataset(path) as ds:
            v = ds["mhd_linear/0/time_slice.toroidal_mode.plasma.b_field_perturbed.coordinate1.real"]
            assert np.array_equal(v[0, 0], field.real)
    extension_round_trip(directory, field)


def extension_round_trip(directory, field):
    """A node of dd/extensions is written and read like an official one."""
    extension = Path(__file__).resolve().parents[2] / "dd" / "extensions" / "mhd_linear_displacement.xml"
    path = "time_slice(1)/toroidal_mode(1)/plasma/displacement/coordinate2/imaginary"
    dd = fortimas.DataDictionary(Path(directory) / "4.1.1.xml", extensions=[extension])
    assert dd.version == "4.1.1"
    assert dd.node("mhd_linear", path) == (fortimas.FLT, 2)
    assert dd.units("mhd_linear", path) == "m"
    ml = fortimas.IDS(dd, "mhd_linear")
    ml["ids_properties/homogeneous_time"] = 1
    ml["time"] = [0.5]
    ml[path] = field.imag
    with tempfile.TemporaryDirectory() as tmp:
        fortimas.write_al(tmp, ml)
        assert np.array_equal(fortimas.read_al(tmp, dd, "mhd_linear")[path], field.imag)
        fortimas.write_netcdf(Path(tmp) / "x.nc", ml)
        assert np.array_equal(fortimas.read_netcdf(Path(tmp) / "x.nc", dd, "mhd_linear")[path], field.imag)


if __name__ == "__main__":
    sys.exit(main())
