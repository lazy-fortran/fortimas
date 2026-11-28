# fortimas roadmap

fortimas reads, writes, validates and converts IMAS data in Fortran, C and Python
without the IMAS Access Layer and without any library besides fortio.

## Requirements

- Official schema: every IDS of every released Data Dictionary (DD) version, taken
  from the `IDSDef.xml` files of
  [iterorganization/IMAS-Data-Dictionaries](https://github.com/iterorganization/IMAS-Data-Dictionaries).
  They are licensed CC-BY-ND-4.0, so the build downloads them (pinned SHA-256)
  and the repository never contains or modifies them.
- Schema evolution: read any DD version and convert to any other, from the
  non-backwards-compatible change records and COCOS labels in `IDSDef.xml`.
- File formats: IMAS netCDF (IMAS-Python convention) and the Access Layer HDF5
  layout, both directions, interoperable with IMAS-Python, IMAS-Core and IMASdd.jl.
- C API: one header `fortimas.h`, opaque handles, explicit ownership, error codes,
  versioned ABI, usable from C, C++, Julia and any FFI.
- Python: `ctypes` over the C API with zero-copy NumPy views. No f90wrap, no
  compiled extension.
- Dependencies: fortio only. Fast builds: no generated Fortran type per IDS node;
  the schema is data, compiled once per DD version into a compact index.

## Layers, bottom up

| # | Repository | Piece | Test oracle |
|---|---|---|---|
| 1 | fortio | `string_t`: deferred-length string with assignment, concatenation, comparison, split, join, replace, number formatting; no `trim` at call sites | behavioural unit tests |
| 2 | fortio | XML pull parser (elements, attributes, text, entities, CDATA, comments), streaming, 30 MB in under 1 s | generated documents, round trip |
| 3 | fortio | HDF5 read: chunked datasets with all chunk indexes (v1 B-tree, single, fixed, extensible array, v2 B-tree), variable-length strings (global heap), dense attributes; write: variable-length strings | files from libhdf5 via `dlopen` |
| 4 | fortimas | schema compiler `IDSDef.xml` -> index (paths, types, ranks, coordinates, units, lifecycle, change records, COCOS labels); CMake download of the DD versions | node counts and spot checks against the XML |
| 5 | fortimas | in-memory IDS tree, path API (`ids%put("profiles_1d(2)/grid/rho_tor_norm", x)`), typed get/put for integer, real, complex, string up to rank 6, validation of types, coordinates and units | round trips of generated data |
| 6 | fortimas | IMAS netCDF backend, read and write, lazy reads | IMAS-Python files and readback |
| 7 | fortimas | Access Layer HDF5 backend, read and write | IMASdd.jl `imas2h5i`/`h5i2imas`, IMAS-Core where available |
| 8 | fortimas | DD conversion in both directions: renames, moves, type changes, COCOS sign changes | IMAS-Python `convert_ids` on the same input |
| 9 | fortimas | C API, `fortimas.h`, C example and C tests | C test programs |
| 10 | fortimas | Python package on `ctypes` | pytest, comparison with IMAS-Python |
| 11 | rmp_torque, libneo | rmp_torque: MARS-F -> `mhd_linear` and `equilibrium` (`mars_to_imas`), IMAS -> Boozer delta\|B\| (`imas_to_boozer`), with the displacement vector of `dd/extensions` until [DD discussion 318](https://github.com/iterorganization/IMAS-Data-Dictionary/discussions/318) is settled. libneo: Fortran IMAS reader for the NTV codes after that; CHEASE files <-> IMAS, IMAS -> PENTRC, IMAS -> NTVTOK | TC24 MARS-F field: Boozer files and torque equal to the direct path |
| 12 | NEO-RT, NEO-2, MILCA | IMAS input via libneo, torque to `core_sources` | TC24 torque tables unchanged |
| 13 | Julia GPEC (upstream) | `KineticForces` from `mhd_linear`, response field written to `mhd_linear` | GPEC harness |
