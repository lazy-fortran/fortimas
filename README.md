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

## Access Layer HDF5

`write_al(dir, list, occurrences, status)` and `read_al(dir, ids, occurrence, status)`
write and read a data entry in the layout of IMAS-Core's HDF5 backend (`imas:hdf5`).
The entry contains `master.h5` with one external link per IDS, and one file
`<ids>.h5` per IDS (`<ids>_<occurrence>.h5` for later occurrences). The datasets
are tensorized over arrays of structures and named `a[]&b&c`, with `_SHAPE` and
`&AOS_SHAPE` datasets. From C the calls are `fortimas_al_write` and
`fortimas_al_read`, and from Python `fortimas.write_al` and `fortimas.read_al`.
Datasets of rank 1 and more have unlimited maximum dimensions and a version 2
B-tree chunk index, as IMAS-Core writes them, so IMAS-Core's `put_slice` can append
time slices to an entry that fortimas wrote.

## Data Dictionary versions

`convert_ids(source, target, status, bridge, identifier_dir)` converts an IDS to
another DD version with the rules of IMAS-Python's `convert_ids`:

- renames and type changes from the DD change records
- nodes missing in the target are dropped
- from DD 3 to 4, the COCOS 11 to 17 sign change of psi-like quantities
- the special migrations, for example the equilibrium boundary to `contour_tree`
- from DD before 3.40 to 3.40 and later, a `pulse_schedule` with heterogeneous
  time gets one time base per top-level structure, the union of its time
  bases, with every signal interpolated onto it (integers take the previous
  value)

`bridge` is DD 3.41.0, which the conversion from DD 3.42 to 4 needs.
`identifier_dir` is the `identifiers` directory of the DD release, which supplies
identifier names and descriptions. From C the call is `fortimas_ids_convert`, and
from Python it is `fortimas.convert(ids, dd, bridge, identifier_dir)`.

## C and Python

`include/fortimas.h` is the C API: opaque handles, status codes, C-order arrays
whose shapes follow the Data Dictionary dimension order. CMake builds it as the
shared library `libfortimas`, with fortio linked in:

```sh
cmake -S . -B build-cmake && cmake --build build-cmake
```

The Python package in `python/` calls that library through `ctypes`; it needs
NumPy and finds the library through `FORTIMAS_LIBRARY` or next to the package.

```python
import fortimas

dd = fortimas.DataDictionary("build/dd/4.1.1.xml")
cp = fortimas.IDS(dd, "core_profiles")
cp["profiles_1d(1)/grid/rho_tor_norm"] = rho
fortimas.write_netcdf("core_profiles.nc", cp)
```

## Data Dictionary

The Data Dictionary definitions are licensed CC-BY-ND-4.0 and are not part of
this repository. `tools/fetch-dd [DIR]` downloads the releases pinned in
`dd/versions.txt` from
[IMAS-Data-Dictionaries](https://github.com/iterorganization/IMAS-Data-Dictionaries)
and checks their SHA-256.

### Extensions

`dd%extend(path, status)`, `fortimas_dd_extend` and
`DataDictionary(path, extensions=[...])` add nodes from a file in the
`IDSDef.xml` layout, whose `IDS` and `field` elements nest the new fields under
existing ones. The official definitions stay unchanged.
`dd/extensions/mhd_linear_displacement.xml` adds
`mhd_linear/time_slice/toroidal_mode/plasma/displacement/coordinate1..3`: the
displacement as a complex vector on the outward normal, `phi_hat x n` and
`phi_hat`. This is the form proposed in
[IMAS-Data-Dictionary discussion 318](https://github.com/iterorganization/IMAS-Data-Dictionary/discussions/318).

IMAS-Python and IMASdd.jl read IMAS-Core HDF5 entries with extension nodes and
skip those nodes, and IMASdd.jl warns about them. IMAS-Python rejects IMAS netCDF
files that contain them.

## Tests

```sh
export FORTIMAS_DD_DIR=$(tools/fetch-dd)
fpm test                                   # Fortran tests
cmake -S . -B build-cmake && cmake --build build-cmake && ctest --test-dir build-cmake
```

The tests compare the Data Dictionary reader with Python's ElementTree, check the
netCDF files with netCDF4-python and `ncdump`, and run the C API from C and Python.
With `FORTIMAS_IMAS_PYTHON` pointing to a Python interpreter that has
`imas-python[netcdf]` and `imas-core` installed, three more CTest cases run on every IDS of DD 3.42.2
and 4.1.1, filled with random data:

- `imas_interop` exchanges the IDS with IMAS-Python in both directions.
- `imas_al` exchanges the IDS with IMAS-Core's HDF5 backend in both directions.
- `imas_convert` converts it to the other version and compares the result with
  IMAS-Python's `convert_ids`.

The plan is in [ROADMAP.md](ROADMAP.md).
