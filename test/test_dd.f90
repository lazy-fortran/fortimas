program test_dd
    use fortio_status, only: fortio_status_t
    use fortio_string, only: string_t, assignment(=), operator(==), operator(//), len
    use fortimas_dd, only: dd_t, strip_indices, DD_IDS, DD_STRUCTURE, DD_AOS, DD_FLT, DD_INT, &
        DD_STR, DD_CPX
    implicit none

    character(len=*), parameter :: path = "build/fortimas-test-dd.xml"
    character(len=*), parameter :: extension = "build/fortimas-test-dd-extension.xml"
    type(dd_t) :: dd
    type(fortio_status_t) :: st
    type(string_t), allocatable :: names(:)
    integer :: i, unit

    open (newunit=unit, file=path, status="replace", action="write")
    write (unit, "(a)") '<?xml version="1.0" encoding="UTF-8"?>'
    write (unit, "(a)") '<IDSs><version>3.99.0</version><cocos>11</cocos>'
    write (unit, "(a)") '<utilities><field name="ignored" path="ignored" data_type="FLT_0D"/></utilities>'
    write (unit, "(a)") '<IDS name="core_profiles" maxoccur="15" lifecycle_status="active" type="dynamic">'
    write (unit, "(a)") ' <field name="profiles_1d" path="profiles_1d" data_type="struct_array"'
    write (unit, "(a)") '  coordinate1="time" maxoccur="unbounded">'
    write (unit, "(a)") '  <field name="grid" path="profiles_1d/grid" data_type="structure">'
    write (unit, "(a)") '   <field name="rho_tor_norm" path="profiles_1d/grid/rho_tor_norm" data_type="flt_1d_type"'
    write (unit, "(a)") '    units="-" coordinate1="1...N" documentation="Normalised &lt;rho&gt;"/>'
    write (unit, "(a)") '   <field name="psi" path="profiles_1d/grid/psi" data_type="FLT_1D" units="Wb"'
    write (unit, "(a)") '    coordinate1="profiles_1d(itime)/grid/rho_tor_norm" cocos_label_transformation="psi_like"/>'
    write (unit, "(a)") '  </field>'
    write (unit, "(a)") '  <field name="label" path="profiles_1d/label" data_type="str_type" change_nbc_version="3.42.0"'
    write (unit, "(a)") '   change_nbc_description="leaf_renamed" change_nbc_previous_name="name"/>'
    write (unit, "(a)") '  <field name="zeff" path="profiles_1d/zeff" data_type="CPX_2D"/>'
    write (unit, "(a)") ' </field>'
    write (unit, "(a)") ' <field name="time" path="time" data_type="FLT_1D" coordinate1="1...N" units="s"/>'
    write (unit, "(a)") ' <field name="homogeneous_time" path="homogeneous_time" data_type="int_type"/>'
    write (unit, "(a)") '</IDS>'
    write (unit, "(a)") '<IDS name="equilibrium" maxoccur="3"><field name="time" path="time" data_type="FLT_1D"/></IDS>'
    write (unit, "(a)") '</IDSs>'
    close (unit)

    call dd%load(path, st)
    if (.not. st%ok()) error stop st%message
    call expect(dd%version == "3.99.0" .and. dd%cocos == 11, "version and COCOS")
    names = dd%ids_names()
    call expect(size(names) == 2, "two IDSs")
    call expect(names(1) == "core_profiles" .and. names(2) == "equilibrium", "IDS names")
    call expect(dd%node("core_profiles", "ignored") == 0, "utilities are not part of an IDS")
    i = dd%ids_root("core_profiles")
    call expect(dd%kind(i) == DD_IDS .and. dd%maxoccur(i) == 15, "IDS root")
    call expect(size(dd%children(i)) == 3, "IDS children")
    i = dd%node("core_profiles", "profiles_1d(3)/grid/rho_tor_norm")
    call expect(i > 0, "lookup ignores indices")
    call expect(dd%kind(i) == DD_FLT .and. dd%rank(i) == 1, "DD 3 flt_1d_type")
    call expect(dd%documentation(i) == "Normalised <rho>", "decoded documentation")
    call expect(dd%full_path(i) == "core_profiles/profiles_1d/grid/rho_tor_norm", "full path")
    call expect(dd%kind(dd%parent(i)) == DD_STRUCTURE, "parent structure")
    call expect(dd%kind(dd%parent(dd%parent(i))) == DD_AOS, "array of structures")
    i = dd%node("core_profiles", "profiles_1d/grid/psi")
    call expect(dd%cocos_label(i) == "psi_like" .and. dd%units(i) == "Wb", "COCOS label")
    call expect(dd%coordinate(1, i) == "profiles_1d(itime)/grid/rho_tor_norm", "coordinate")
    i = dd%node("core_profiles", "profiles_1d/label")
    call expect(dd%kind(i) == DD_STR .and. dd%rank(i) == 0, "str_type")
    call expect(dd%nbc_previous_name(i) == "name", "rename record")
    i = dd%node("core_profiles", "profiles_1d/zeff")
    call expect(dd%kind(i) == DD_CPX .and. dd%rank(i) == 2, "CPX_2D")
    call expect(dd%kind_name(i) == "CPX_2D", "kind name")
    i = dd%node("core_profiles", "homogeneous_time")
    call expect(dd%kind(i) == DD_INT .and. dd%kind_name(i) == "INT_0D", "int_type")
    call expect(dd%node("equilibrium", "time") > 0, "second IDS")
    call expect(strip_indices("a(1)/b(i1)/c") == "a/b/c", "strip indices")

    open (newunit=unit, file=extension, status="replace", action="write")
    write (unit, "(a)") '<IDSs><version>9.9.9</version><cocos>17</cocos>'
    write (unit, "(a)") '<IDS name="core_profiles"><field name="profiles_1d" path="profiles_1d">'
    write (unit, "(a)") ' <field name="grid" path="profiles_1d/grid">'
    write (unit, "(a)") '  <field name="rho_pol" path="profiles_1d/grid/rho_pol" data_type="FLT_1D" units="-"/>'
    write (unit, "(a)") ' </field>'
    write (unit, "(a)") ' <field name="extra" path="profiles_1d/extra" data_type="structure">'
    write (unit, "(a)") '  <field name="value" path="profiles_1d/extra/value" data_type="INT_0D"/>'
    write (unit, "(a)") ' </field>'
    write (unit, "(a)") '</field></IDS>'
    write (unit, "(a)") '<IDS name="new_ids"><field name="time" path="time" data_type="FLT_1D"/></IDS>'
    write (unit, "(a)") '</IDSs>'
    close (unit)
    call dd%extend(extension, st)
    if (.not. st%ok()) error stop st%message
    call expect(dd%version == "3.99.0" .and. dd%cocos == 11, "an extension keeps version and COCOS")
    i = dd%node("core_profiles", "profiles_1d/grid/rho_pol")
    call expect(i > 0 .and. dd%parent(i) == dd%node("core_profiles", "profiles_1d/grid"), "new leaf in an existing structure")
    call expect(size(dd%children(dd%parent(i))) == 3 .and. dd%position(i) == 3, "new leaf follows the existing ones")
    i = dd%node("core_profiles", "profiles_1d/extra/value")
    call expect(dd%kind(i) == DD_INT .and. dd%kind(dd%parent(i)) == DD_STRUCTURE, "new structure")
    call expect(size(dd%children(dd%ids_root("core_profiles"))) == 3, "existing nodes are not duplicated")
    names = dd%ids_names()
    call expect(size(names) == 3 .and. names(3) == "new_ids", "new IDS")

contains

    subroutine expect(condition, what)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: what

        if (.not. condition) error stop what
    end subroutine expect

end program test_dd
