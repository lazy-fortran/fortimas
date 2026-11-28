/* C API: build an IDS, write and read an IMAS netCDF file, compare. Needs
 * FORTIMAS_DD_DIR with 4.1.1.xml; without it the test passes without checks. */
#include <fortimas.h>

#include <stdio.h>
#include <sys/stat.h>
#include <stdlib.h>
#include <string.h>

static void check(int code, const char *what)
{
    if (code != FORTIMAS_OK) {
        char message[512];
        fortimas_last_error(message, sizeof message);
        fprintf(stderr, "%s failed (%d): %s\n", what, code, message);
        exit(1);
    }
}

static void expect(int condition, const char *what)
{
    if (!condition) {
        fprintf(stderr, "check failed: %s\n", what);
        exit(1);
    }
}

int main(void)
{
    const char *dir = getenv("FORTIMAS_DD_DIR");
    char path[4096], text[256];
    fortimas_dd *dd = NULL;
    fortimas_ids *ml = NULL, *back = NULL;
    double re[3][2], got[3][2];
    int64_t shape[2] = {3, 2}, s[FORTIMAS_MAX_RANK];
    int32_t n_phi = 3, ht = 1, n_got = 0;
    int kind, rank, i, j, occurrence = 0, count;
    const char *names[2] = {"first", "second"};

    expect(fortimas_api_version() == FORTIMAS_API_VERSION, "API version");
    if (dir == NULL || dir[0] == '\0') {
        printf("FORTIMAS_DD_DIR not set, C API not checked\n");
        return 77;
    }
    snprintf(path, sizeof path, "%s/4.1.1.xml", dir);
    check(fortimas_dd_load(path, &dd), "dd_load");
    check(fortimas_dd_version(dd, text, sizeof text), "dd_version");
    expect(strcmp(text, "4.1.1") == 0, "DD version");
    check(fortimas_node(dd, "mhd_linear", "time_slice(1)/toroidal_mode(2)/plasma/grid/dim1", &kind, &rank), "node");
    expect(kind == FORTIMAS_FLT && rank == 1, "node kind and rank");
    expect(fortimas_node(dd, "mhd_linear", "nothing/here", &kind, &rank) == FORTIMAS_ENOTFOUND, "unknown node");
    expect(fortimas_dd_version(dd, text, 3) == FORTIMAS_ERANGE, "small buffer");

    check(fortimas_ids_new(dd, "mhd_linear", &ml), "ids_new");
    check(fortimas_ids_put_int(ml, "ids_properties/homogeneous_time", 0, NULL, &ht), "put homogeneous_time");
    check(fortimas_ids_put_int(ml, "time_slice(1)/toroidal_mode(1)/n_phi", 0, NULL, &n_phi), "put n_phi");
    for (i = 0; i < 3; i++)
        for (j = 0; j < 2; j++)
            re[i][j] = 10.0 * i + j;
    check(fortimas_ids_put_double(ml, "time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/real",
                                  2, shape, &re[0][0]), "put 2-D");
    check(fortimas_ids_put_string(ml, "ids_properties/comment", "from C"), "put string");
    {
        fortimas_ids *ctl = NULL;
        char name[64];
        check(fortimas_ids_new(dd, "controllers", &ctl), "ids_new controllers");
        check(fortimas_ids_put_strings(ctl, "linear_controller(1)/input_names", 2, names), "put strings");
        check(fortimas_ids_get_strings(ctl, "linear_controller(1)/input_names", 2, name, sizeof name), "get strings");
        expect(strcmp(name, "second") == 0, "string array element");
        fortimas_ids_free(ctl);
    }
    expect(fortimas_ids_put_double(ml, "time_slice(1)/toroidal_mode(1)/n_phi", 0, NULL, re[0]) == FORTIMAS_ETYPE,
           "type checked");

    check(fortimas_netcdf_write("build/fortimas-capi.nc", &ml, &occurrence, 1), "netcdf_write");
    check(fortimas_netcdf_read("build/fortimas-capi.nc", dd, "mhd_linear", 0, &back), "netcdf_read");

    check(fortimas_ids_shape(back, "time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/real",
                             &rank, s), "shape");
    expect(rank == 2 && s[0] == 3 && s[1] == 2, "shape in DD order");
    check(fortimas_ids_get_double(back, "time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/real",
                                  &got[0][0], 6), "get 2-D");
    for (i = 0; i < 3; i++)
        for (j = 0; j < 2; j++)
            expect(got[i][j] == re[i][j], "2-D values in C order");
    check(fortimas_ids_get_int(back, "time_slice(1)/toroidal_mode(1)/n_phi", &n_got, 1), "get int");
    expect(n_got == 3, "int value");
    check(fortimas_ids_get_string(back, "ids_properties/comment", text, sizeof text), "get string");
    expect(strcmp(text, "from C") == 0, "string value");
    check(fortimas_ids_count(back, "time_slice(1)/toroidal_mode", &count), "count");
    expect(count == 1, "count value");

    /* Access Layer HDF5 entry: the same values back */
    {
        fortimas_ids *al = NULL;
        mkdir("build/capi-al", 0755);
        check(fortimas_al_write("build/capi-al", &ml, &occurrence, 1), "al_write");
        check(fortimas_al_read("build/capi-al", dd, "mhd_linear", 0, &al), "al_read");
        check(fortimas_ids_get_double(al, "time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/real",
                                      &got[0][0], 6), "al get 2-D");
        for (i = 0; i < 3; i++)
            for (j = 0; j < 2; j++)
                expect(got[i][j] == re[i][j], "al 2-D values");
        fortimas_ids_free(al);
    }

    /* DD 4 to 3.42: 3.42 has n_phi besides the older n_tor, and psi changes sign
     * from COCOS 17 to 11 */
    {
        fortimas_dd *dd3 = NULL;
        fortimas_ids *cp = NULL, *ml3 = NULL, *cp3 = NULL;
        double psi[2] = {1.0, 2.5}, psi3[2] = {0.0, 0.0};
        int64_t two = 2;

        snprintf(path, sizeof path, "%s/3.42.2.xml", dir);
        check(fortimas_dd_load(path, &dd3), "dd_load 3.42.2");
        check(fortimas_ids_convert(ml, dd3, NULL, NULL, &ml3), "convert mhd_linear");
        check(fortimas_ids_get_int(ml3, "time_slice(1)/toroidal_mode(1)/n_phi", &n_got, 1), "get n_phi");
        expect(n_got == 3, "n_phi kept in DD 3.42");
        check(fortimas_ids_has(ml3, "time_slice(1)/toroidal_mode(1)/n_tor", &count), "has n_tor");
        expect(count == 0, "n_tor stays empty");
        check(fortimas_ids_new(dd, "core_profiles", &cp), "ids_new core_profiles");
        check(fortimas_ids_put_int(cp, "ids_properties/homogeneous_time", 0, NULL, &ht), "put homogeneous_time");
        check(fortimas_ids_put_double(cp, "profiles_1d(1)/grid/psi", 1, &two, psi), "put psi");
        check(fortimas_ids_convert(cp, dd3, NULL, NULL, &cp3), "convert core_profiles");
        check(fortimas_ids_get_double(cp3, "profiles_1d(1)/grid/psi", psi3, 2), "get psi");
        expect(psi3[0] == -1.0 && psi3[1] == -2.5, "psi sign changed");
        fortimas_ids_free(cp3);
        fortimas_ids_free(ml3);
        fortimas_ids_free(cp);
        fortimas_dd_free(dd3);
    }

    fortimas_ids_free(back);
    fortimas_ids_free(ml);
    fortimas_dd_free(dd);
    return 0;
}
