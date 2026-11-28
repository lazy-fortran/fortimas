"""IMAS data without the IMAS Access Layer: Python bindings of the fortimas C API.

Paths are relative to the IDS, with array-of-structure elements counted from 1:
``ids["profiles_1d(2)/grid/rho_tor_norm"]``. Arrays are NumPy arrays in C order whose
first axis belongs to coordinate1 of the Data Dictionary.
"""

import ctypes
import ctypes.util
import os
from pathlib import Path

import numpy as np

__all__ = ["DataDictionary", "IDS", "FortimasError", "read_netcdf", "write_netcdf"]

IDS_KIND, STRUCTURE, AOS, STR, INT, FLT, CPX = range(7)
MAX_RANK = 6
_c_char_p = ctypes.c_char_p
_handle = ctypes.c_void_p


class FortimasError(RuntimeError):
    """A fortimas call failed; ``code`` is the negative status of the C API."""

    def __init__(self, code, message):
        super().__init__(f"{message} (code {code})")
        self.code = code


def _load_library():
    names = [os.environ.get("FORTIMAS_LIBRARY", "")]
    here = Path(__file__).parent
    names += [str(here / name) for name in ("libfortimas.so", "libfortimas.dylib", "fortimas.dll")]
    names.append(ctypes.util.find_library("fortimas") or "")
    for name in names:
        if name and Path(name).exists():
            return ctypes.CDLL(name)
    raise OSError("libfortimas not found; set FORTIMAS_LIBRARY")


_lib = _load_library()


def _signature(name, *args):
    function = getattr(_lib, name)
    function.argtypes = list(args)
    function.restype = ctypes.c_int
    return function


_signature("fortimas_last_error", ctypes.c_char_p, ctypes.c_size_t)
_signature("fortimas_dd_load", _c_char_p, ctypes.POINTER(_handle))
_signature("fortimas_dd_version", _handle, ctypes.c_char_p, ctypes.c_size_t)
_signature("fortimas_dd_extend", _handle, _c_char_p)
_signature("fortimas_node", _handle, _c_char_p, _c_char_p, ctypes.POINTER(ctypes.c_int),
           ctypes.POINTER(ctypes.c_int))
_signature("fortimas_node_units", _handle, _c_char_p, _c_char_p, ctypes.c_char_p, ctypes.c_size_t)
_signature("fortimas_ids_new", _handle, _c_char_p, ctypes.POINTER(_handle))
_signature("fortimas_ids_has", _handle, _c_char_p, ctypes.POINTER(ctypes.c_int))
_signature("fortimas_ids_count", _handle, _c_char_p, ctypes.POINTER(ctypes.c_int))
_signature("fortimas_ids_resize", _handle, _c_char_p, ctypes.c_int)
_signature("fortimas_ids_shape", _handle, _c_char_p, ctypes.POINTER(ctypes.c_int),
           ctypes.POINTER(ctypes.c_int64 * MAX_RANK))
for _kind, _ctype in (("double", ctypes.c_double), ("int", ctypes.c_int32), ("complex", ctypes.c_double)):
    _signature(f"fortimas_ids_put_{_kind}", _handle, _c_char_p, ctypes.c_int,
               ctypes.POINTER(ctypes.c_int64), ctypes.c_void_p)
    _signature(f"fortimas_ids_get_{_kind}", _handle, _c_char_p, ctypes.c_void_p, ctypes.c_int64)
_signature("fortimas_ids_put_string", _handle, _c_char_p, _c_char_p)
_signature("fortimas_ids_put_strings", _handle, _c_char_p, ctypes.c_int64, ctypes.POINTER(_c_char_p))
_signature("fortimas_ids_get_string", _handle, _c_char_p, ctypes.c_char_p, ctypes.c_size_t)
_signature("fortimas_ids_get_strings", _handle, _c_char_p, ctypes.c_int64, ctypes.c_char_p,
           ctypes.c_size_t)
_signature("fortimas_ids_filled_count", _handle, ctypes.POINTER(ctypes.c_int64))
_signature("fortimas_ids_filled_path", _handle, ctypes.c_int64, ctypes.c_char_p, ctypes.c_size_t)
_signature("fortimas_netcdf_write", _c_char_p, ctypes.POINTER(_handle), ctypes.POINTER(ctypes.c_int),
           ctypes.c_int)
_signature("fortimas_netcdf_read", _c_char_p, _handle, _c_char_p, ctypes.c_int, ctypes.POINTER(_handle))
_signature("fortimas_al_write", _c_char_p, ctypes.POINTER(_handle), ctypes.POINTER(ctypes.c_int), ctypes.c_int)
_signature("fortimas_al_read", _c_char_p, _handle, _c_char_p, ctypes.c_int, ctypes.POINTER(_handle))
_signature("fortimas_ids_convert", _handle, _handle, _handle, _c_char_p, ctypes.POINTER(_handle))
_lib.fortimas_dd_free.argtypes = [_handle]
_lib.fortimas_dd_free.restype = None
_lib.fortimas_ids_free.argtypes = [_handle]
_lib.fortimas_ids_free.restype = None


def _check(code):
    if code != 0:
        buffer = ctypes.create_string_buffer(4096)
        _lib.fortimas_last_error(buffer, len(buffer))
        raise FortimasError(code, buffer.value.decode("utf-8", "replace"))


def _text(call, *args):
    """Call a C function that fills a text buffer, growing the buffer as needed."""
    size = 256
    while True:
        buffer = ctypes.create_string_buffer(size)
        code = call(*args, buffer, size)
        if code != -60 or size > 1 << 26:
            _check(code)
            return buffer.value.decode("utf-8")
        size *= 16


def _b(text):
    return text.encode("utf-8")


class DataDictionary:
    """A Data Dictionary release, read from its IDSDef.xml."""

    def __init__(self, path, extensions=()):
        handle = _handle()
        _check(_lib.fortimas_dd_load(_b(os.fspath(path)), ctypes.byref(handle)))
        self._handle = handle
        for extension in extensions:
            self.extend(extension)

    def extend(self, path):
        """Add the nodes of an extension file in IDSDef.xml layout."""
        _check(_lib.fortimas_dd_extend(self._handle, _b(os.fspath(path))))

    def __del__(self):
        if getattr(self, "_handle", None):
            _lib.fortimas_dd_free(self._handle)
            self._handle = None

    @property
    def version(self):
        return _text(_lib.fortimas_dd_version, self._handle)

    def node(self, ids, path):
        """Kind (STRUCTURE, AOS, STR, INT, FLT, CPX) and rank of a node."""
        kind, rank = ctypes.c_int(), ctypes.c_int()
        _check(_lib.fortimas_node(self._handle, _b(ids), _b(path), ctypes.byref(kind), ctypes.byref(rank)))
        return kind.value, rank.value

    def units(self, ids, path):
        return _text(_lib.fortimas_node_units, self._handle, _b(ids), _b(path))


class IDS:
    """An IDS in memory, filled and read by path."""

    def __init__(self, dd, name, _handle_value=None):
        self.dd = dd
        self.name = name
        if _handle_value is None:
            _handle_value = _handle()
            _check(_lib.fortimas_ids_new(dd._handle, _b(name), ctypes.byref(_handle_value)))
        self._handle = _handle_value

    def __del__(self):
        if getattr(self, "_handle", None):
            _lib.fortimas_ids_free(self._handle)
            self._handle = None

    def __contains__(self, path):
        has = ctypes.c_int()
        _check(_lib.fortimas_ids_has(self._handle, _b(path), ctypes.byref(has)))
        return bool(has.value)

    def count(self, path):
        """Number of elements of an array of structures."""
        n = ctypes.c_int()
        _check(_lib.fortimas_ids_count(self._handle, _b(path), ctypes.byref(n)))
        return n.value

    def resize(self, path, n):
        _check(_lib.fortimas_ids_resize(self._handle, _b(path), n))

    def filled(self):
        """Paths of all filled leaves."""
        n = ctypes.c_int64()
        _check(_lib.fortimas_ids_filled_count(self._handle, ctypes.byref(n)))
        return [_text(_lib.fortimas_ids_filled_path, self._handle, k) for k in range(n.value)]

    def __setitem__(self, path, value):
        kind, rank = self.dd.node(self.name, path)
        if kind == STR:
            if rank == 0:
                _check(_lib.fortimas_ids_put_string(self._handle, _b(path), _b(str(value))))
            else:
                items = [_b(str(v)) for v in value]
                array = (_c_char_p * len(items))(*items)
                _check(_lib.fortimas_ids_put_strings(self._handle, _b(path), len(items), array))
            return
        dtype = {INT: np.int32, FLT: np.float64, CPX: np.complex128}.get(kind)
        if dtype is None:
            raise FortimasError(-4, f"{self.name}/{path} is not a leaf")
        # asarray keeps scalars 0-d, ascontiguousarray would make them 1-d
        data = np.asarray(value, dtype=dtype, order="C")
        if data.ndim != rank:
            raise FortimasError(-4, f"{self.name}/{path} has rank {rank}, not {data.ndim}")
        shape = (ctypes.c_int64 * max(rank, 1))(*data.shape)
        put = {INT: _lib.fortimas_ids_put_int, FLT: _lib.fortimas_ids_put_double,
               CPX: _lib.fortimas_ids_put_complex}[kind]
        _check(put(self._handle, _b(path), rank, shape, data.ctypes.data))

    def __getitem__(self, path):
        kind, rank = self.dd.node(self.name, path)
        if kind == STR:
            if rank == 0:
                return _text(_lib.fortimas_ids_get_string, self._handle, _b(path))
            n = self.shape(path)[0]
            return [_text(_lib.fortimas_ids_get_strings, self._handle, _b(path), k + 1) for k in range(n)]
        dtype = {INT: np.int32, FLT: np.float64, CPX: np.complex128}.get(kind)
        if dtype is None:
            raise FortimasError(-4, f"{self.name}/{path} is not a leaf")
        shape = self.shape(path)
        data = np.empty(shape, dtype=dtype)
        get = {INT: _lib.fortimas_ids_get_int, FLT: _lib.fortimas_ids_get_double,
               CPX: _lib.fortimas_ids_get_complex}[kind]
        _check(get(self._handle, _b(path), data.ctypes.data, data.size))
        return data[()] if rank == 0 else data

    def shape(self, path):
        rank = ctypes.c_int()
        shape = (ctypes.c_int64 * MAX_RANK)()
        _check(_lib.fortimas_ids_shape(self._handle, _b(path), ctypes.byref(rank), ctypes.byref(shape)))
        return tuple(shape[: rank.value])


def write_netcdf(path, ids, occurrences=None):
    """Write IDSs to an IMAS netCDF file; ``ids`` is an IDS or a list of them."""
    if isinstance(ids, IDS):
        ids = [ids]
    occurrences = occurrences or [0] * len(ids)
    handles = (_handle * len(ids))(*[x._handle for x in ids])
    occ = (ctypes.c_int * len(ids))(*occurrences)
    _check(_lib.fortimas_netcdf_write(_b(os.fspath(path)), handles, occ, len(ids)))


def read_netcdf(path, dd, name, occurrence=0):
    """Read occurrence ``occurrence`` of IDS ``name`` from an IMAS netCDF file."""
    handle = _handle()
    _check(_lib.fortimas_netcdf_read(_b(os.fspath(path)), dd._handle, _b(name), occurrence,
                                     ctypes.byref(handle)))
    return IDS(dd, name, handle)


def write_al(directory, ids, occurrences=None):
    """Write IDSs as an IMAS Access Layer HDF5 data entry in the existing ``directory``."""
    if isinstance(ids, IDS):
        ids = [ids]
    occurrences = occurrences or [0] * len(ids)
    handles = (_handle * len(ids))(*[x._handle for x in ids])
    occ = (ctypes.c_int * len(ids))(*occurrences)
    _check(_lib.fortimas_al_write(_b(os.fspath(directory)), handles, occ, len(ids)))


def read_al(directory, dd, name, occurrence=0):
    """Read occurrence ``occurrence`` of IDS ``name`` from an IMAS Access Layer HDF5 entry."""
    handle = _handle()
    _check(_lib.fortimas_al_read(_b(os.fspath(directory)), dd._handle, _b(name), occurrence,
                                 ctypes.byref(handle)))
    return IDS(dd, name, handle)


def convert(ids, dd, bridge=None, identifier_dir=None):
    """The IDS ``ids`` converted to the Data Dictionary ``dd``.

    ``bridge`` is DD 3.41.0, used from DD 3.42 to DD 4, and ``identifier_dir`` the
    identifiers directory of the DD release, for identifier names and descriptions.
    """
    handle = _handle()
    _check(_lib.fortimas_ids_convert(ids._handle, dd._handle, bridge._handle if bridge else None,
                                 _b(os.fspath(identifier_dir)) if identifier_dir else None,
                                 ctypes.byref(handle)))
    return IDS(dd, ids.name, handle)
