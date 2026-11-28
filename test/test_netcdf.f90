!> IMAS netCDF round trip of core_profiles and mhd_linear with Data Dictionary 4.1.1 from
!> FORTIMAS_DD_DIR; the file is also checked by netCDF4-python (fixtures/nc_check.py).
program test_netcdf
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio_status, only: fortio_status_t
    use fortio_string, only: string_t, string, assignment(=), operator(==), operator(//), len
    use fortio_h5write, only: h5_writer_t
    use fortio_h5read, only: h5_reader_t
    use fortimas_dd, only: dd_t
    use fortimas_ids, only: ids_t
    use fortimas_netcdf, only: write_ids, read_ids
    implicit none

    character(len=4096) :: dir
    character(len=*), parameter :: file = "build/fortimas-test.nc"
    type(dd_t), target :: dd
    type(ids_t) :: cp, ml, cp2, ml2
    type(h5_writer_t) :: w
    type(h5_reader_t) :: r
    type(fortio_status_t) :: st
    type(string_t), allocatable :: a(:), b(:)
    integer :: n, i, j, exit_code
    real(real64), allocatable :: x(:), y(:), x2(:, :), y2(:, :)
    complex(real64), allocatable :: z(:, :), z2(:, :)
    type(string_t) :: s1, s2

    call get_environment_variable("FORTIMAS_DD_DIR", dir, n)
    if (n == 0) then
        print "(a)", "FORTIMAS_DD_DIR not set, netCDF round trip not checked"
        stop 77
    end if
    call dd%load(dir(1:n) // "/4.1.1.xml", st)
    call check()

    call cp%init(dd, "core_profiles", st)
    call check()
    call cp%put("ids_properties/homogeneous_time", 1_int32, st)
    call cp%put("ids_properties/comment", "fortimas round trip", st)
    call cp%put("time", [0.0_real64, 0.1_real64, 0.2_real64], st)
    call check()
    do i = 1, 3
        ! ragged radial grids and a varying number of ions
        call cp%put("profiles_1d(" // txt(i) // ")/grid/rho_tor_norm", &
            [(real(j, real64) / (4 + i), j=0, 4 + i)], st)
        call check()
        call cp%put("profiles_1d(" // txt(i) // ")/electrons/temperature", &
            [(1000.0_real64 * i * (1 - real(j, real64) / (4 + i)), j=0, 4 + i)], st)
        call check()
        call cp%put("profiles_1d(" // txt(i) // ")/time", 0.1_real64 * (i - 1), st)
        do j = 1, i
            call cp%put("profiles_1d(" // txt(i) // ")/ion(" // txt(j) // ")/name", &
                trim(merge("D ", "T ", j == 1)) // txt(i), st)
            call check()
            call cp%put("profiles_1d(" // txt(i) // ")/ion(" // txt(j) // ")/z_ion", real(j, real64), st)
            call check()
        end do
    end do

    call ml%init(dd, "mhd_linear", st)
    call check()
    call ml%put("ids_properties/homogeneous_time", 1_int32, st)
    call ml%put("time", [0.5_real64], st)
    call ml%put("time_slice(1)/toroidal_mode(1)/n_phi", 3_int32, st)
    call check()
    call ml%put("time_slice(1)/toroidal_mode(1)/plasma/grid/dim1", [0.1_real64, 0.5_real64, 0.9_real64], st)
    call ml%put("time_slice(1)/toroidal_mode(1)/plasma/grid/dim2", [-2.0_real64, -1.0_real64], st)
    call check()
    allocate (z(3, 2))
    do i = 1, 3
        do j = 1, 2
            z(i, j) = cmplx(i + 0.25_real64 * j, -i * j, real64)
        end do
    end do
    call ml%put("time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/real", real(z), st)
    call check()
    call ml%put("time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/imaginary", aimag(z), st)
    call check()

    call w%create(file, st)
    call check()
    call write_ids(w, cp, 0, st)
    call check()
    call write_ids(w, ml, 0, st)
    call check()
    call w%close(st)
    call check()

    call r%open(file, st)
    call check()
    call cp2%init(dd, "core_profiles", st)
    call read_ids(r, cp2, 0, st)
    call check()
    call ml2%init(dd, "mhd_linear", st)
    call read_ids(r, ml2, 0, st)
    call check()
    call r%close(st)

    a = cp%filled()
    b = cp2%filled()
    call expect(size(b) > 0, "core_profiles read back")
    do i = 1, size(a)
        if (a(i)%starts_with("ids_properties/version_put")) cycle
        call expect(any(b == a(i)), "missing after round trip: " // a(i)%str())
    end do
    call expect(size(a) == size(b), "same filled leaves")
    do i = 1, 3
        call cp%get("profiles_1d(" // txt(i) // ")/electrons/temperature", x, st)
        call cp2%get("profiles_1d(" // txt(i) // ")/electrons/temperature", y, st)
        call check()
        call expect(size(x) == size(y), "ragged size")
        call expect(all(x == y), "ragged values")
        call expect(cp2%count("profiles_1d(" // txt(i) // ")/ion") == i, "ion count")
        call cp2%get("profiles_1d(" // txt(i) // ")/ion(" // txt(i) // ")/name", s2, st)
        call check()
        call cp%get("profiles_1d(" // txt(i) // ")/ion(" // txt(i) // ")/name", s1, st)
        call expect(s1 == s2, "ion name")
    end do
    call ml2%get("time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/real", x2, st)
    call check()
    call ml2%get("time_slice(1)/toroidal_mode(1)/plasma/b_field_perturbed/coordinate1/imaginary", y2, st)
    call check()
    call expect(all(shape(x2) == [3, 2]), "2-D shape in DD order")
    z2 = cmplx(x2, y2, real64)
    call expect(all(z2 == z), "2-D values in DD order")

    call execute_command_line("python3 test/fixtures/nc_check.py " // file, exitstat=exit_code)
    if (exit_code /= 0) error stop "netCDF4-python rejects the file"

contains

    function txt(i) result(t)
        integer, intent(in) :: i
        character(len=:), allocatable :: t
        type(string_t) :: s

        s = string(i)
        t = s%str()
    end function txt

    subroutine check()
        if (.not. st%ok()) error stop st%message
    end subroutine check

    subroutine expect(condition, what)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: what

        if (.not. condition) error stop what
    end subroutine expect

end program test_netcdf
