program test_ids
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio_status, only: fortio_status_t
    use fortio_string, only: string_t, string, assignment(=), operator(==), len
    use fortimas_dd, only: dd_t
    use fortimas_ids, only: ids_t
    implicit none

    character(len=*), parameter :: path = "build/fortimas-test-ids.xml"
    type(dd_t), target :: dd
    type(ids_t) :: cp
    type(fortio_status_t) :: st
    real(real64), allocatable :: rho(:), z(:, :)
    real(real64) :: t
    complex(real64), allocatable :: zeff(:, :)
    integer(int32) :: ht
    type(string_t), allocatable :: filled(:)
    type(string_t) :: label
    integer :: unit, i

    open (newunit=unit, file=path, status="replace", action="write")
    write (unit, "(a)") '<IDSs><version>4.1.1</version><cocos>17</cocos>'
    write (unit, "(a)") '<IDS name="core_profiles">'
    write (unit, "(a)") ' <field name="ids_properties" path="ids_properties" data_type="structure">'
    write (unit, "(a)") '  <field name="homogeneous_time" path="ids_properties/homogeneous_time" data_type="INT_0D"/>'
    write (unit, "(a)") '  <field name="comment" path="ids_properties/comment" data_type="STR_0D"/>'
    write (unit, "(a)") ' </field>'
    write (unit, "(a)") ' <field name="profiles_1d" path="profiles_1d" data_type="struct_array">'
    write (unit, "(a)") '  <field name="grid" path="profiles_1d/grid" data_type="structure">'
    write (unit, "(a)") '   <field name="rho_tor_norm" path="profiles_1d/grid/rho_tor_norm" data_type="FLT_1D"/>'
    write (unit, "(a)") '  </field>'
    write (unit, "(a)") '  <field name="ion" path="profiles_1d/ion" data_type="struct_array">'
    write (unit, "(a)") '   <field name="label" path="profiles_1d/ion/label" data_type="STR_0D"/>'
    write (unit, "(a)") '   <field name="z" path="profiles_1d/ion/z" data_type="FLT_2D"/>'
    write (unit, "(a)") '  </field>'
    write (unit, "(a)") '  <field name="zeff" path="profiles_1d/zeff" data_type="CPX_2D"/>'
    write (unit, "(a)") '  <field name="time" path="profiles_1d/time" data_type="FLT_0D"/>'
    write (unit, "(a)") ' </field>'
    write (unit, "(a)") ' <field name="time" path="time" data_type="FLT_1D"/>'
    write (unit, "(a)") '</IDS></IDSs>'
    close (unit)
    call dd%load(path, st)
    call check()

    call cp%init(dd, "core_profiles", st)
    call check()
    call cp%put("ids_properties/homogeneous_time", 1_int32, st)
    call check()
    call cp%put("ids_properties/comment", "first try", st)
    call check()
    call cp%put("profiles_1d(2)/grid/rho_tor_norm", [0.0_real64, 0.5_real64, 1.0_real64], st)
    call check()
    call expect(cp%count("profiles_1d") == 2, "elements created up to the index")
    call cp%put("profiles_1d(2)/ion(3)/label", "D", st)
    call check()
    call cp%put("profiles_1d(2)/ion(3)/z", reshape([(real(i, real64), i=1, 6)], [2, 3]), st)
    call check()
    call cp%put("profiles_1d(1)/zeff", reshape([(cmplx(i, -i, real64), i=1, 4)], [2, 2]), st)
    call check()
    call cp%put("profiles_1d(1)/time", 0.25_real64, st)
    call check()

    call cp%put("time", [(0.5_real64 * i, i=0, 2)], st)
    call check()
    call cp%get("time", rho, st)
    call check()
    call expect(lbound(rho, 1) == 1 .and. rho(1) == 0.0_real64, "lower bound 1 from an array constructor from 0")
    call cp%get("profiles_1d(2)/grid/rho_tor_norm", rho, st)
    call check()
    call expect(size(rho) == 3 .and. rho(2) == 0.5_real64, "1-D round trip")
    call cp%get("profiles_1d(2)/ion(3)/z", z, st)
    call check()
    call expect(all(shape(z) == [2, 3]) .and. z(2, 3) == 6.0_real64, "2-D round trip in DD order")
    call cp%get("profiles_1d(1)/zeff", zeff, st)
    call check()
    call expect(zeff(1, 2) == cmplx(3, -3, real64), "complex round trip")
    call cp%get_scalar("profiles_1d(1)/time", t, st)
    call check()
    call expect(t == 0.25_real64, "scalar round trip")
    call cp%get_scalar("ids_properties/homogeneous_time", ht, st)
    call check()
    call expect(ht == 1, "integer scalar")
    call cp%get("profiles_1d(2)/ion(3)/label", label, st)
    call check()
    call expect(label == "D", "string scalar")
    call expect(all(cp%shape("profiles_1d(2)/ion(3)/z") == [2_int64, 3_int64]), "shape")

    call expect(cp%has("profiles_1d(2)/ion(3)/label"), "has a filled leaf")
    call expect(.not. cp%has("profiles_1d(1)/grid/rho_tor_norm"), "unfilled leaf")
    call expect(cp%has("time"), "filled root leaf")
    call expect(cp%count("profiles_1d(2)/ion") == 3, "nested count")

    call cp%put("profiles_1d(1)/grid/rho_tor_norm", 1.0_real64, st)
    call expect(.not. st%ok(), "rank is checked")
    call cp%put("profiles_1d(1)/time", [1.0_real64], st)
    call expect(.not. st%ok(), "scalar rank is checked")
    call cp%put("profiles_1d(1)/grid/psi", [1.0_real64], st)
    call expect(.not. st%ok(), "unknown path")
    call cp%put("profiles_1d/time", 1.0_real64, st)
    call expect(.not. st%ok(), "missing index")
    call cp%put("time(2)", [1.0_real64], st)
    call expect(.not. st%ok(), "index on a leaf")
    call cp%get("profiles_1d(1)/grid/rho_tor_norm", rho, st)
    call expect(.not. st%ok(), "empty leaf")

    call cp%resize("profiles_1d", 1, st)
    call check()
    call expect(cp%count("profiles_1d") == 1, "resize down")
    filled = cp%filled()
    call expect(size(filled) == 5, "filled leaves")
    call expect(filled(1) == "ids_properties/homogeneous_time", "first filled path")
    call expect(filled(3) == "profiles_1d(1)/zeff", "indexed filled path")

contains

    subroutine check()
        if (.not. st%ok()) error stop st%message
    end subroutine check

    subroutine expect(condition, what)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: what

        if (.not. condition) error stop what
    end subroutine expect

end program test_ids
