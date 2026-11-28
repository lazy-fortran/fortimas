# fortimas

IMAS data in Fortran, C and Python without the IMAS Access Layer: the Data
Dictionary of any release, IDSs in memory with a path API, and IMAS netCDF files
read and written following the IMAS conventions for the netCDF data format. The only dependency is
[fortio](https://github.com/lazy-fortran/fortio), which reads and writes HDF5 and
netCDF-4 in Fortran.

```fortran
use fortimas_dd, only: dd_t
use fortimas_ids, only: ids_t
use fortimas_netcdf, only: write_ids

type(dd_t), target :: dd
type(ids_t) :: cp

call dd%load("build/dd/4.1.1.xml", status)
call cp%init(dd, "core_profiles", status)
call cp%put("ids_properties/homogeneous_time", 1, status)
call cp%put("profiles_1d(1)/grid/rho_tor_norm", rho, status)
```

Paths are relative to the IDS, with array-of-structure elements counted from 1.
Arrays keep the Data Dictionary dimension order (coordinate1 first).

## Data Dictionary

The Data Dictionary definitions are licensed CC-BY-ND-4.0 and are not part of
this repository. `tools/fetch-dd [DIR]` downloads the releases pinned in
`dd/versions.txt` from
[IMAS-Data-Dictionaries](https://github.com/iterorganization/IMAS-Data-Dictionaries)
and checks their SHA-256.

## Tests

```sh
export FORTIMAS_DD_DIR=$(tools/fetch-dd)
fpm test
```

The tests compare the Data Dictionary reader with Python's ElementTree and check
the netCDF files with netCDF4-python and `ncdump`.

The plan is in [ROADMAP.md](ROADMAP.md).
