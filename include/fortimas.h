/*
 * fortimas C API: IMAS Data Dictionary, IDSs in memory and IMAS netCDF files.
 *
 * Conventions
 *   - Every function returns 0 on success and a negative error code otherwise;
 *     fortimas_last_error() copies the message of the last failure.
 *   - Handles are opaque; the caller frees every handle it receives.
 *   - Paths are relative to the IDS, with array-of-structure elements counted from 1:
 *     "profiles_1d(2)/ion(1)/temperature".
 *   - Array data are in C order (last index fastest). shape[] lists the extents in
 *     Data Dictionary order: shape[0] belongs to coordinate1.
 *   - Complex data are interleaved (real, imaginary) doubles.
 *   - Strings are UTF-8 and NUL-terminated; output buffers are always NUL-terminated
 *     and a too small buffer gives FORTIMAS_ERANGE.
 *   - The error message is shared by all threads; calls on one IDS must not overlap.
 */
#ifndef FORTIMAS_H
#define FORTIMAS_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define FORTIMAS_API_VERSION 1

enum {
    FORTIMAS_OK = 0,
    FORTIMAS_EIO = -1,
    FORTIMAS_EFORMAT = -2,
    FORTIMAS_ENOTFOUND = -3,
    FORTIMAS_ETYPE = -4,
    FORTIMAS_ESHAPE = -5,
    FORTIMAS_ENOTSUP = -6,
    FORTIMAS_ESTATE = -7,
    FORTIMAS_EEXIST = -8,
    FORTIMAS_ERANGE = -60
};

/* Kinds of Data Dictionary nodes (fortimas_node). */
enum {
    FORTIMAS_IDS = 0,
    FORTIMAS_STRUCTURE = 1,
    FORTIMAS_AOS = 2,
    FORTIMAS_STR = 3,
    FORTIMAS_INT = 4,
    FORTIMAS_FLT = 5,
    FORTIMAS_CPX = 6
};

#define FORTIMAS_MAX_RANK 6

typedef struct fortimas_dd fortimas_dd;
typedef struct fortimas_ids fortimas_ids;

int fortimas_api_version(void);
int fortimas_last_error(char *buffer, size_t size);

/* Data Dictionary definition (an IDSDef.xml). */
int fortimas_dd_load(const char *path, fortimas_dd **dd);
/* Add the nodes of an extension file (IDSDef.xml layout) to dd. Existing nodes stay unchanged. */
int fortimas_dd_extend(fortimas_dd *dd, const char *path);
void fortimas_dd_free(fortimas_dd *dd);
int fortimas_dd_version(const fortimas_dd *dd, char *buffer, size_t size);
/* Kind and rank of a node; path may contain indices. */
int fortimas_node(const fortimas_dd *dd, const char *ids, const char *path, int *kind, int *rank);
int fortimas_node_units(const fortimas_dd *dd, const char *ids, const char *path, char *buffer, size_t size);

/* IDSs in memory. The Data Dictionary must outlive the IDS. */
int fortimas_ids_new(const fortimas_dd *dd, const char *name, fortimas_ids **ids);
void fortimas_ids_free(fortimas_ids *ids);
int fortimas_ids_has(fortimas_ids *ids, const char *path, int *has);
int fortimas_ids_count(fortimas_ids *ids, const char *path, int *count);
int fortimas_ids_resize(fortimas_ids *ids, const char *path, int count);
int fortimas_ids_shape(fortimas_ids *ids, const char *path, int *rank, int64_t shape[FORTIMAS_MAX_RANK]);
int fortimas_ids_put_double(fortimas_ids *ids, const char *path, int rank, const int64_t *shape, const double *data);
int fortimas_ids_put_int(fortimas_ids *ids, const char *path, int rank, const int64_t *shape, const int32_t *data);
int fortimas_ids_put_complex(fortimas_ids *ids, const char *path, int rank, const int64_t *shape, const double *data);
int fortimas_ids_put_string(fortimas_ids *ids, const char *path, const char *value);
int fortimas_ids_put_strings(fortimas_ids *ids, const char *path, int64_t count, const char *const *values);
/* Copy a leaf; size is the capacity of data in elements. */
int fortimas_ids_get_double(fortimas_ids *ids, const char *path, double *data, int64_t size);
int fortimas_ids_get_int(fortimas_ids *ids, const char *path, int32_t *data, int64_t size);
int fortimas_ids_get_complex(fortimas_ids *ids, const char *path, double *data, int64_t size);
int fortimas_ids_get_string(fortimas_ids *ids, const char *path, char *buffer, size_t size);
/* Element index (from 1) of a STR_1D leaf. */
int fortimas_ids_get_strings(fortimas_ids *ids, const char *path, int64_t index, char *buffer, size_t size);
/* Paths of all filled leaves, in Data Dictionary order. */
int fortimas_ids_filled_count(fortimas_ids *ids, int64_t *count);
int fortimas_ids_filled_path(fortimas_ids *ids, int64_t index, char *buffer, size_t size);

/* IMAS netCDF files. write stores n IDSs, ids[k] as occurrence occurrences[k]. */
int fortimas_netcdf_write(const char *path, fortimas_ids *const *ids, const int *occurrences, int n);
int fortimas_netcdf_read(const char *path, const fortimas_dd *dd, const char *name, int occurrence, fortimas_ids **ids);

/* IMAS Access Layer HDF5 data entries (the IMAS-Core HDF5 backend): write stores n
 * IDSs, ids[k] as occurrence occurrences[k], in the existing directory dir, with a
 * master.h5 linking exactly these. */
int fortimas_al_write(const char *dir, fortimas_ids *const *ids, const int *occurrences, int n);
int fortimas_al_read(const char *dir, const fortimas_dd *dd, const char *name, int occurrence, fortimas_ids **ids);

/* Convert an IDS to the Data Dictionary dd, following the NBC rules of IMAS-Python's
 * convert_ids. bridge is DD 3.41.0 (needed from DD 3.42 to DD 4, else NULL) and
 * identifier_dir the identifiers directory of the DD release (or NULL). */
int fortimas_ids_convert(fortimas_ids *source, const fortimas_dd *dd, const fortimas_dd *bridge,
                         const char *identifier_dir, fortimas_ids **ids);

#ifdef __cplusplus
}
#endif

#endif
