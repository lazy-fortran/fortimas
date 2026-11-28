!> Conversion of an IDS between Data Dictionary versions.
!>
!> The rules follow IMAS-Python's `convert_ids` (imas/ids_convert.py, 2.3.1): renames
!> and type changes from the NBC metadata of the newer DD, nodes missing in the target,
!> and for DD 3 to 4 the COCOS 11 to 17 sign changes of psi-like quantities and the
!> special migrations (closed contours, pf_active connections, name/identifier,
!> ids_properties/source, magnetics, equilibrium boundary to contour_tree).
module fortimas_convert
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio_status, only: fortio_status_t, FORTIO_EFORMAT
    use fortio_string, only: string_t, string, join, assignment(=), operator(//), &
        operator(==), operator(/=)
    use fortio_xml, only: xml_reader_t, XML_START, XML_TEXT, XML_EOF, XML_ERROR
    use fortimas_map, only: map_t
    use fortimas_dd, only: dd_t, strip_indices, DD_IDS, DD_STRUCTURE, DD_AOS, DD_STR, DD_INT, DD_FLT, DD_CPX
    use fortimas_ids, only: ids_t, ids_node_t, leaf_t
    implicit none
    private

    public :: convert_ids, identifier_t

    ! type-change handlers (`type_change` in IMAS-Python's NBCPathMap); NONE marks a
    ! type change without conversion
    integer, parameter :: TC_ABSENT = -1, TC_NONE = 0, TC_STRUCT_AOS = 1, TC_0D_1D = 2, &
        TC_IDENTIFIER = 3, TC_FLT_INT = 4, TC_REMOVE_LAST_COND = 5, TC_REPEAT_FIRST_COND = 6, &
        TC_REMOVE_LAST_CENTRE = 7, TC_REPEAT_LAST_CENTRE = 8, TC_SOURCE = 9, &
        TC_NAME_IDENTIFIER = 10, TC_METHOD_IP = 11
    ! post-processing of a converted node
    integer, parameter :: PP_REMOVE_LAST = 1, PP_REPEAT_FIRST = 2, PP_COCOS = 3, &
        PP_CIRCUIT_3TO4 = 4, PP_CIRCUIT_4TO3 = 5

    !> One direction of the path map of an IDS between two DD versions.
    type :: path_map_t
        type(map_t) :: index
        integer :: n = 0
        type(string_t), allocatable :: key(:), target(:)
        !> The path has a rename entry; `gone` when it does not exist in the target.
        logical, allocatable :: renamed(:), gone(:)
        integer, allocatable :: type_change(:), post(:)
        logical :: boundary_3to4 = .false.
    contains
        procedure :: at => map_at
        procedure :: find => map_find
        procedure :: set_path => map_set_path
        procedure :: has_path => map_has_path
    end type path_map_t

    !> Names of an identifier enumeration by index, from a DD identifier XML file.
    type :: identifier_t
        type(string_t) :: file
        integer, allocatable :: index(:)
        type(string_t), allocatable :: name(:), description(:)
    contains
        procedure :: load => identifier_load
    end type identifier_t

    !> 3 to 4 sign changes not covered by the psi_like and dodpsi_like COCOS labels
    !> (IMAS-Python `_3to4_sign_flip_paths`).
    character(len=*), parameter :: SIGN_FLIPS(*) = [character(len=64) :: &
        "core_instant_changes:change/profiles_1d/grid/psi_magnetic_axis", &
        "core_instant_changes:change/profiles_1d/grid/psi_boundary", &
        "core_profiles:profiles_1d/grid/psi_magnetic_axis", &
        "core_profiles:profiles_1d/grid/psi_boundary", &
        "core_sources:source/profiles_1d/grid/psi_magnetic_axis", &
        "core_sources:source/profiles_1d/grid/psi_boundary", &
        "core_transport:model/profiles_1d/grid_d/psi_magnetic_axis", &
        "core_transport:model/profiles_1d/grid_d/psi_boundary", &
        "core_transport:model/profiles_1d/grid_v/psi_magnetic_axis", &
        "core_transport:model/profiles_1d/grid_v/psi_boundary", &
        "core_transport:model/profiles_1d/grid_flux/psi_magnetic_axis", &
        "core_transport:model/profiles_1d/grid_flux/psi_boundary", &
        "disruption:global_quantities/psi_halo_boundary", &
        "disruption:profiles_1d/grid/psi_magnetic_axis", &
        "disruption:profiles_1d/grid/psi_boundary", &
        "ece:channel/beam_tracing/beam/position/psi", &
        "ece:psi_normalization/psi_magnetic_axis", &
        "ece:psi_normalization/psi_boundary", &
        "edge_profiles:profiles_1d/grid/psi", &
        "edge_profiles:profiles_1d/grid/psi_magnetic_axis", &
        "edge_profiles:profiles_1d/grid/psi_boundary", &
        "equilibrium:time_slice/boundary/psi", &
        "equilibrium:time_slice/global_quantities/q_min/psi", &
        "equilibrium:time_slice/ggd/psi/values", &
        "mhd:ggd/psi/values", &
        "pellets:time_slice/pellet/path_profiles/psi", &
        "plasma_profiles:profiles_1d/grid/psi", &
        "plasma_profiles:profiles_1d/grid/psi_magnetic_axis", &
        "plasma_profiles:profiles_1d/grid/psi_boundary", &
        "plasma_profiles:ggd/psi/values", &
        "plasma_sources:source/profiles_1d/grid/psi", &
        "plasma_sources:source/profiles_1d/grid/psi_magnetic_axis", &
        "plasma_sources:source/profiles_1d/grid/psi_boundary", &
        "plasma_transport:model/profiles_1d/grid_d/psi", &
        "plasma_transport:model/profiles_1d/grid_d/psi_magnetic_axis", &
        "plasma_transport:model/profiles_1d/grid_d/psi_boundary", &
        "plasma_transport:model/profiles_1d/grid_v/psi", &
        "plasma_transport:model/profiles_1d/grid_v/psi_magnetic_axis", &
        "plasma_transport:model/profiles_1d/grid_v/psi_boundary", &
        "plasma_transport:model/profiles_1d/grid_flux/psi", &
        "plasma_transport:model/profiles_1d/grid_flux/psi_magnetic_axis", &
        "plasma_transport:model/profiles_1d/grid_flux/psi_boundary", &
        "radiation:process/profiles_1d/grid/psi_magnetic_axis", &
        "radiation:process/profiles_1d/grid/psi_boundary", &
        "reflectometer_profile:psi_normalization/psi_magnetic_axis", &
        "reflectometer_profile:psi_normalization/psi_boundary", &
        "reflectometer_fluctuation:psi_normalization/psi_magnetic_axis", &
        "reflectometer_fluctuation:psi_normalization/psi_boundary", &
        "runaway_electrons:profiles_1d/grid/psi_magnetic_axis", &
        "runaway_electrons:profiles_1d/grid/psi_boundary", &
        "sawteeth:profiles_1d/grid/psi_magnetic_axis", &
        "sawteeth:profiles_1d/grid/psi_boundary", &
        "summary:global_quantities/psi_external_average/value", &
        "summary:local/magnetic_axis/position/psi", &
        "transport_solver_numerics:solver_1d/grid/psi_magnetic_axis", &
        "transport_solver_numerics:solver_1d/grid/psi_boundary", &
        "transport_solver_numerics:derivatives_1d/grid/psi_magnetic_axis", &
        "transport_solver_numerics:derivatives_1d/grid/psi_boundary", &
        "wall:description_ggd/ggd/psi/values", &
        "waves:coherent_wave/profiles_1d/grid/psi_magnetic_axis", &
        "waves:coherent_wave/profiles_1d/grid/psi_boundary", &
        "waves:coherent_wave/profiles_2d/grid/psi", &
        "waves:coherent_wave/beam_tracing/beam/position/psi"]

contains

    function txt(s) result(c)
        type(string_t), intent(in) :: s
        character(len=:), allocatable :: c

        c = s%str()
    end function txt

    ! ------------------------------------------------------------------ path map

    integer function map_find(this, path)
        class(path_map_t), intent(in) :: this
        character(len=*), intent(in) :: path

        map_find = this%index%get(path)
    end function map_find

    !> Entry of `path`, created when absent.
    integer function map_at(this, path)
        class(path_map_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(string_t), allocatable :: ks(:), ts(:)
        logical, allocatable :: rs(:), gs(:)
        integer, allocatable :: tc(:), pp(:)
        integer :: m

        map_at = this%index%get(path)
        if (map_at > 0) return
        if (.not. allocated(this%key)) then
            allocate (this%key(64), this%target(64), this%renamed(64), this%gone(64), &
                this%type_change(64), this%post(64))
        end if
        if (this%n == size(this%key)) then
            m = 2 * this%n
            allocate (ks(m), ts(m), rs(m), gs(m), tc(m), pp(m))
            ks(1:this%n) = this%key(1:this%n)
            ts(1:this%n) = this%target(1:this%n)
            rs(1:this%n) = this%renamed(1:this%n)
            gs(1:this%n) = this%gone(1:this%n)
            tc(1:this%n) = this%type_change(1:this%n)
            pp(1:this%n) = this%post(1:this%n)
            call move_alloc(ks, this%key)
            call move_alloc(ts, this%target)
            call move_alloc(rs, this%renamed)
            call move_alloc(gs, this%gone)
            call move_alloc(tc, this%type_change)
            call move_alloc(pp, this%post)
        end if
        this%n = this%n + 1
        map_at = this%n
        this%key(map_at) = path
        this%target(map_at) = ""
        this%renamed(map_at) = .false.
        this%gone(map_at) = .false.
        this%type_change(map_at) = TC_ABSENT
        this%post(map_at) = 0
        call this%index%set(path, map_at)
    end function map_at

    !> Rename entry: `target` is the new path, or gone when `target` is empty.
    subroutine map_set_path(this, path, target)
        class(path_map_t), intent(inout) :: this
        character(len=*), intent(in) :: path, target
        integer :: e

        e = this%at(path)
        this%renamed(e) = .true.
        this%target(e) = target
        this%gone(e) = len(target) == 0
    end subroutine map_set_path

    logical function map_has_path(this, path)
        class(path_map_t), intent(in) :: this
        character(len=*), intent(in) :: path
        integer :: e

        e = this%find(path)
        map_has_path = .false.
        if (e > 0) map_has_path = this%renamed(e)
    end function map_has_path

    ! ------------------------------------------------------------------ DD helpers

    !> Version as major, minor, patch.
    function parse_version(text) result(v)
        character(len=*), intent(in) :: text
        integer :: v(3)
        type(string_t) :: s
        type(string_t), allocatable :: parts(:)
        integer :: i
        logical :: ok

        v = 0
        s = trim(adjustl(text))
        parts = s%split(".")
        do i = 1, min(3, size(parts))
            v(i) = int(parts(i)%to_int(ok))
        end do
    end function parse_version

    !> -1, 0 or 1 as version a is older, equal or newer than b.
    integer function compare(a, b)
        integer, intent(in) :: a(3), b(3)
        integer :: i

        compare = 0
        do i = 1, 3
            if (a(i) /= b(i)) then
                compare = merge(1, -1, a(i) > b(i))
                return
            end if
        end do
    end function compare

    !> All nodes of IDS `ids` below its root, in DD order.
    function ids_nodes(dd, ids) result(nodes)
        type(dd_t), intent(in) :: dd
        character(len=*), intent(in) :: ids
        integer, allocatable :: nodes(:)
        integer :: root, n, top

        root = dd%ids_root(ids)
        if (root == 0) then
            allocate (nodes(0))
            return
        end if
        allocate (nodes(dd%count))
        n = 0
        top = root
        call visit(dd%first_child(root))
        nodes = nodes(1:n)

    contains

        recursive subroutine visit(first)
            integer, intent(in) :: first
            integer :: c

            c = first
            do while (c > 0)
                n = n + 1
                nodes(n) = c
                call visit(dd%first_child(c))
                c = dd%next_sibling(c)
            end do
        end subroutine visit

    end function ids_nodes

    !> Parents of `path`, nearest last: "a/b/c" gives "a", "a/b".
    function parents(path) result(p)
        character(len=*), intent(in) :: path
        type(string_t), allocatable :: p(:)
        integer :: i

        allocate (p(0))
        do i = 1, len(path)
            if (path(i:i) == "/") p = [p, string_t_of(path(1:i - 1))]
        end do
    end function parents

    function string_t_of(c) result(s)
        character(len=*), intent(in) :: c
        type(string_t) :: s

        s = c
    end function string_t_of

    !> Replace the first occurrence of `old` in `text` by `new`.
    function replace_first(text, old, new) result(r)
        character(len=*), intent(in) :: text, old, new
        character(len=:), allocatable :: r
        integer :: i

        i = index(text, old)
        if (i == 0) then
            r = text
        else
            r = text(1:i - 1) // new // text(i + len(old):)
        end if
    end function replace_first

    logical function same_type(dd_a, a, dd_b, b)
        type(dd_t), intent(in) :: dd_a, dd_b
        integer, intent(in) :: a, b

        same_type = dd_a%kind(a) == dd_b%kind(b) .and. dd_a%rank(a) == dd_b%rank(b)
    end function same_type

    ! ------------------------------------------------------------------ version map

    !> Path maps old to new and new to old of IDS `ids` between DD `old` (older) and DD
    !> `new` (IMAS-Python `DDVersionMap`). `bridge` is DD 3.41.0, needed from DD 3.42
    !> to DD 4 for nodes that 3.42 kept under their DD 3.41 names.
    recursive subroutine build_maps(old, new, ids, o2n, n2o, bridge)
        type(dd_t), intent(in) :: old, new
        character(len=*), intent(in) :: ids
        type(path_map_t), intent(inout) :: o2n, n2o
        type(dd_t), intent(in), optional :: bridge
        integer, allocatable :: old_nodes(:), new_nodes(:)
        ! `at` may grow the map arrays, so its result is stored before indexing them
        integer :: vold(3), vnew(3), k, node, onode, i, e, slot
        type(string_t), allocatable :: versions(:), names(:)
        type(string_t) :: desc, new_path, old_path, s
        integer, allocatable :: parsed(:, :)

        vold = parse_version(old%version%str())
        vnew = parse_version(new%version%str())
        old_nodes = ids_nodes(old, ids)
        new_nodes = ids_nodes(new, ids)

        do k = 1, size(new_nodes)
            node = new_nodes(k)
            desc = new%nbc_description(node)
            if (desc%length() == 0) cycle
            new_path = new%path(node)
            s = new%nbc_version(node)
            versions = s%split(",")
            allocate (parsed(3, size(versions)))
            do i = 1, size(versions)
                parsed(:, i) = parse_version(versions(i)%str())
            end do
            if (compare(parsed(:, size(versions)), vold) <= 0) then
                deallocate (parsed)
                cycle
            end if
            select case (desc%str())
            case ("aos_renamed", "leaf_renamed", "structure_renamed")
                s = new%nbc_previous_name(node)
                names = s%split(",")
                do i = 1, size(versions)
                    if (compare(parsed(:, i), vold) > 0) exit
                end do
                if (i <= size(names)) then
                    old_path = old_path_of(txt(new_path), txt(names(i)))
                    onode = old%node(ids, txt(old_path))
                    if (onode > 0) then
                        if (check_type(onode, node)) call add_rename(txt(old_path), txt(new_path), .true.)
                    end if
                end if
            case ("repeat_children_first_point")
                old_path = parent_renamed(txt(new_path))
                slot = n2o%at(txt(new_path))
                n2o%post(slot) = PP_REMOVE_LAST
                slot = o2n%at(txt(old_path))
                o2n%post(slot) = PP_REPEAT_FIRST
            case ("repeat_children_first_point_conditional", &
                    "repeat_children_first_point_conditional_sibling", &
                    "repeat_children_first_point_conditional_sibling_dynamic")
                old_path = parent_renamed(txt(new_path))
                slot = n2o%at(txt(new_path))
                n2o%type_change(slot) = TC_REMOVE_LAST_COND
                slot = o2n%at(txt(old_path))
                o2n%type_change(slot) = TC_REPEAT_FIRST_COND
            case ("remove_last_point_if_open_annular_centreline")
                old_path = parent_renamed(txt(new_path))
                slot = n2o%at(txt(new_path))
                n2o%type_change(slot) = TC_REPEAT_LAST_CENTRE
                slot = o2n%at(txt(old_path))
                o2n%type_change(slot) = TC_REMOVE_LAST_CENTRE
            end select
            deallocate (parsed)
        end do

        ! common paths keep their type or are marked as a type change
        do k = 1, size(old_nodes)
            onode = old_nodes(k)
            node = new%node(ids, txt(old%path(onode)))
            if (node == 0) cycle
            if (n2o%has_path(txt(old%path(onode))) .or. o2n%has_path(txt(old%path(onode)))) cycle
            e = check_type_int(onode, node)
        end do

        call map_missing(n2o, new, new_nodes, old, ids)
        call map_missing(o2n, old, old_nodes, new, ids)

        if (vold(1) == 3 .and. vnew(1) == 4) then
            call apply_3to4()
            call map_missing(o2n, old, old_nodes, new, ids)
        end if

    contains

        !> IMAS-Python `get_old_path`: the renamed last part, then parent renames.
        recursive function old_path_of(path, previous) result(p)
            character(len=*), intent(in) :: path, previous
            type(string_t) :: p
            integer :: i

            i = index(path, "/", back=.true.)
            if (i > 0) then
                p = parent_renamed(path(1:i) // previous)
            else
                p = parent_renamed(previous)
            end if
        end function old_path_of

        !> IMAS-Python `process_parent_renames`: the nearest renamed parent structure.
        recursive function parent_renamed(path) result(p)
            character(len=*), intent(in) :: path
            type(string_t) :: p
            type(string_t), allocatable :: up(:)
            integer :: i, e, pn

            p = path
            up = parents(path)
            do i = size(up), 1, -1
                e = n2o%find(txt(up(i)))
                if (e == 0) cycle
                if (.not. n2o%renamed(e) .or. n2o%gone(e)) cycle
                pn = new%node(ids, txt(up(i)))
                if (pn == 0) cycle
                if (new%kind(pn) == DD_STRUCTURE .or. new%kind(pn) == DD_AOS) then
                    p = replace_first(path, txt(up(i)), txt(n2o%target(e)))
                    exit
                end if
            end do
        end function parent_renamed

        recursive logical function check_type(o, n)
            integer, intent(in) :: o, n

            check_type = check_type_int(o, n) /= 0
        end function check_type

        !> IMAS-Python `_check_data_type`: 1 if the type is the same or convertible
        !> (the handler is recorded), 0 if the path is dropped.
        recursive integer function check_type_int(o, n) result(ok)
            integer, intent(in) :: o, n
            integer :: handler
            character(len=:), allocatable :: op, np

            ok = 1
            if (same_type(old, o, new, n)) return
            op = txt(old%path(o))
            np = txt(new%path(n))
            handler = TC_NONE
            if ((old%kind(o) == DD_STRUCTURE .and. new%kind(n) == DD_AOS) .or. &
                (old%kind(o) == DD_AOS .and. new%kind(n) == DD_STRUCTURE)) then
                handler = TC_STRUCT_AOS
            else if (old%kind(o) == new%kind(n) .and. old%kind(o) >= DD_STR .and. &
                     min(old%rank(o), new%rank(n)) == 0 .and. max(old%rank(o), new%rank(n)) == 1) then
                handler = TC_0D_1D
            else if (old%kind(o) == DD_INT .and. old%rank(o) == 1 .and. &
                     new%identifier(n)%length() > 0) then
                handler = TC_IDENTIFIER
            else if (old%rank(o) == 0 .and. new%rank(n) == 0 .and. &
                     ((old%kind(o) == DD_FLT .and. new%kind(n) == DD_INT) .or. &
                      (old%kind(o) == DD_INT .and. new%kind(n) == DD_FLT))) then
                handler = TC_FLT_INT
            end if
            slot = n2o%at(np)
            n2o%type_change(slot) = handler
            slot = o2n%at(op)
            o2n%type_change(slot) = handler
            if (handler == TC_NONE) then
                call n2o%set_path(np, "")
                call o2n%set_path(op, "")
                ok = 0
            end if
        end function check_type_int

        !> IMAS-Python `_add_rename`, recursively for the children.
        recursive subroutine add_rename(op, np, reciprocal)
            character(len=*), intent(in) :: op, np
            logical, intent(in) :: reciprocal
            integer :: o, c
            character(len=:), allocatable :: child_new

            call o2n%set_path(op, np)
            if (reciprocal) call n2o%set_path(np, op)
            o = old%node(ids, op)
            if (o == 0) return
            c = old%first_child(o)
            do while (c > 0)
                child_new = replace_first(txt(old%path(c)), op, np)
                if (new%node(ids, child_new) > 0) call add_rename(txt(old%path(c)), child_new, reciprocal)
                c = old%next_sibling(c)
            end do
        end subroutine add_rename

        recursive subroutine apply_3to4()
            type(string_t) :: label, p, parent, np
            type(path_map_t) :: b2n, n2b
            integer :: j, e2, id_node
            character(len=:), allocatable :: name_path, id_path, index_path, new_parent, &
                desc_path, new_name_path

            ! COCOS 11 to 17: psi-like quantities change sign
            do k = 1, size(old_nodes)
                label = old%cocos_label(old_nodes(k))
                if (label == "psi_like" .or. label == "dodpsi_like") &
                    call cocos_rule(txt(old%path(old_nodes(k))))
            end do
            do j = 1, size(SIGN_FLIPS)
                if (index(SIGN_FLIPS(j), ids // ":") == 1) &
                    call cocos_rule(trim(SIGN_FLIPS(j)(len(ids) + 2:)))
            end do
            if (ids == "equilibrium") o2n%boundary_3to4 = .true.
            if (ids == "pf_active") then
                slot = n2o%at("circuit/connections")
                n2o%post(slot) = PP_CIRCUIT_4TO3
                slot = o2n%at("circuit/connections")
                o2n%post(slot) = PP_CIRCUIT_3TO4
            end if
            ! ids_properties/source becomes provenance/node(1)/reference(1)/name
            call o2n%set_path("ids_properties/source", "ids_properties/provenance")
            slot = o2n%at("ids_properties/source")
            o2n%type_change(slot) = TC_SOURCE

            ! DD 3.42 keeps some nodes under both names: follow the DD 3.41 renames
            if (vold(2) >= 42 .and. present(bridge)) then
                if (bridge%ids_root(ids) > 0) then
                    call build_maps(bridge, new, ids, b2n, n2b)
                    do j = 1, o2n%n
                        if (.not. (o2n%renamed(j) .and. o2n%gone(j))) cycle
                        e2 = b2n%find(txt(o2n%key(j)))
                        if (e2 == 0) cycle
                        if (.not. b2n%renamed(e2)) cycle
                        call o2n%set_path(txt(o2n%key(j)), txt(b2n%target(e2)))
                        p = o2n%key(j) // "/"
                        do e = 1, b2n%n
                            if (.not. b2n%renamed(e)) cycle
                            if (index(txt(b2n%key(e)), txt(p)) == 1) &
                                call o2n%set_path(txt(b2n%key(e)), txt(b2n%target(e)))
                        end do
                    end do
                end if
            end if

            if (ids == "magnetics") then
                call add_rename("bpol_probe", "b_field_pol_probe", .false.)
                call add_rename("method", "ip", .false.)
                slot = o2n%at("method")
                o2n%type_change(slot) = TC_METHOD_IP
            end if

            ! parent/name and parent/identifier become parent/description and parent/name
            do k = 1, size(old_nodes)
                name_path = txt(old%path(old_nodes(k)))
                if (old%name(old_nodes(k)) /= "name") cycle
                if (index(name_path, "/") == 0) cycle
                parent = name_path(1:index(name_path, "/", back=.true.) - 1)
                id_path = txt(parent) // "/identifier"
                index_path = txt(parent) // "/index"
                new_parent = txt(parent)
                e = o2n%find(txt(parent))
                if (e > 0) then
                    if (o2n%renamed(e) .and. .not. o2n%gone(e)) new_parent = txt(o2n%target(e))
                end if
                desc_path = new_parent // "/description"
                new_name_path = new_parent // "/name"
                id_node = old%node(ids, id_path)
                if (id_node == 0) cycle
                if (old%node(ids, index_path) > 0) cycle
                if (new%node(ids, desc_path) == 0 .or. new%node(ids, new_name_path) == 0) cycle
                call add_rename(name_path, desc_path, .true.)
                slot = o2n%at(name_path)
                o2n%type_change(slot) = TC_NAME_IDENTIFIER
                call add_rename(id_path, new_name_path, .true.)
            end do
            np = ""
        end subroutine apply_3to4

        recursive subroutine cocos_rule(op)
            character(len=*), intent(in) :: op
            character(len=:), allocatable :: np
            integer :: e

            np = op
            e = o2n%find(op)
            if (e > 0) then
                if (o2n%renamed(e)) np = txt(o2n%target(e))
            end if
            slot = n2o%at(np)
            n2o%post(slot) = PP_COCOS
            slot = o2n%at(op)
            o2n%post(slot) = PP_COCOS
        end subroutine cocos_rule

    end subroutine build_maps

    !> IMAS-Python `_map_missing`: paths of `dd` absent from `other` and not renamed
    !> are dropped, at the outermost structure without renamed children.
    subroutine map_missing(m, dd, nodes, other, ids)
        type(path_map_t), intent(inout) :: m
        type(dd_t), intent(in) :: dd, other
        integer, intent(in) :: nodes(:)
        character(len=*), intent(in) :: ids
        type(map_t) :: with_renames, skipped
        type(string_t), allocatable :: up(:), missing(:)
        integer :: k, j, e
        logical :: skip
        character(len=:), allocatable :: p

        do e = 1, m%n
            if (.not. m%renamed(e)) cycle
            up = parents(txt(m%key(e)))
            do j = 1, size(up)
                call with_renames%set(txt(up(j)), 1)
            end do
        end do
        allocate (missing(0))
        do k = 1, size(nodes)
            p = txt(dd%path(nodes(k)))
            if (other%node(ids, p) > 0) cycle
            if (m%has_path(p)) cycle
            missing = [missing, dd%path(nodes(k))]
        end do
        call sort_strings(missing)
        do k = 1, size(missing)
            p = txt(missing(k))
            if (with_renames%get(p) > 0) cycle
            up = parents(p)
            skip = .false.
            do j = 1, size(up)
                if (skipped%get(txt(up(j))) > 0) skip = .true.
            end do
            if (skip) cycle
            call skipped%set(p, 1)
            call m%set_path(p, "")
        end do
    end subroutine map_missing

    subroutine sort_strings(a)
        type(string_t), intent(inout) :: a(:)
        type(string_t) :: t
        integer :: i, j

        do i = 2, size(a)
            t = a(i)
            j = i - 1
            do while (j >= 1)
                if (.not. (t%str() < a(j)%str())) exit
                a(j + 1) = a(j)
                j = j - 1
            end do
            a(j + 1) = t
        end do
    end subroutine sort_strings

    ! ------------------------------------------------------------------ conversion

    !> Convert `source` into `target`, which `target%init` has set up for another
    !> DD version of the same IDS. `bridge` (DD 3.41.0) is used from DD 3.42 to DD 4.
    !> `identifier_dir` holds the identifier enumerations of the target DD (the
    !> `identifiers` directory of the DD release, as `utilities/...xml`).
    subroutine convert_ids(source, target, status, bridge, identifier_dir)
        type(ids_t), intent(inout), target :: source
        type(ids_t), intent(inout), target :: target
        type(fortio_status_t), intent(inout) :: status
        type(dd_t), intent(in), optional :: bridge
        character(len=*), intent(in), optional :: identifier_dir
        type(path_map_t) :: o2n, n2o
        integer :: vs(3), vt(3)
        logical :: down
        !> pulse_schedule from DD < 3.40 with heterogeneous time: every top-level
        !> structure gets one time base, `timebase`, while `resampling` is set.
        logical :: pulse_schedule_3to4, resampling
        real(real64), allocatable :: timebase(:)
        integer(int32) :: ht
        !> Indexed source path of the structure whose child is being converted.
        character(len=:), allocatable :: current_source

        if (source%name /= target%name) then
            call status%set(FORTIO_EFORMAT, "cannot convert " // source%name%str() // &
                " into " // target%name%str())
            return
        end if
        vs = parse_version(source%dd%version%str())
        vt = parse_version(target%dd%version%str())
        if (source%name == "pulse_schedule" .and. compare(vs, [3, 40, 0]) < 0 .and. &
            compare(vt, [3, 40, 0]) >= 0) then
            call source%get_scalar("ids_properties/homogeneous_time", ht, status)
            pulse_schedule_3to4 = status%ok() .and. ht == 0
            call status%clear()
        else
            pulse_schedule_3to4 = .false.
        end if
        resampling = .false.
        down = compare(vs, vt) > 0
        if (down) then
            call build_maps(target%dd, source%dd, source%name%str(), o2n, n2o, bridge)
            call copy_structure(source%root, "", "", "", n2o)
        else
            call build_maps(source%dd, target%dd, source%name%str(), o2n, n2o, bridge)
            call copy_structure(source%root, "", "", "", o2n)
            if (o2n%boundary_3to4) call boundary_3to4()
        end if

    contains

        logical recursive function has_data(n) result(yes)
            type(ids_node_t), intent(in) :: n
            integer :: i

            yes = allocated(n%leaf)
            if (yes) return
            if (allocated(n%items)) then
                yes = size(n%items) > 0
                return
            end if
            if (.not. allocated(n%fields)) return
            do i = 1, size(n%fields)
                if (n%fields(i)%dd == 0) cycle
                if (has_data(n%fields(i))) then
                    yes = .true.
                    return
                end if
            end do
        end function has_data

        !> Join a path prefix (with indices) and a relative part.
        function cat(prefix, part) result(p)
            character(len=*), intent(in) :: prefix, part
            character(len=:), allocatable :: p

            if (len(prefix) == 0) then
                p = part
            else if (len(part) == 0) then
                p = prefix
            else
                p = prefix // "/" // part
            end if
        end function cat

        !> IMAS-Python `IDSPath.goto`: the indexed target path of DD path `dd_path`,
        !> taking the indices of the common part with the target structure `tprefix`.
        function locate(tprefix, dd_path) result(p)
            character(len=*), intent(in) :: tprefix, dd_path
            character(len=:), allocatable :: p
            type(string_t) :: a, b
            type(string_t), allocatable :: tp(:), rp(:)
            integer :: i, common, j

            a = tprefix
            b = dd_path
            if (len(tprefix) == 0) then
                p = dd_path
                return
            end if
            tp = a%split("/")
            rp = b%split("/")
            common = 0
            do i = 1, min(size(tp), size(rp))
                j = index(tp(i)%str(), "(")
                if (j > 0) then
                    if (tp(i)%str() == "" .or. tp(i)%slice(1, j - 1) /= rp(i)) exit
                else
                    if (tp(i) /= rp(i)) exit
                end if
                common = i
            end do
            p = ""
            do i = 1, common
                p = cat(p, tp(i)%str())
            end do
            do i = common + 1, size(rp)
                p = cat(p, rp(i)%str())
            end do
        end function locate

        !> IMAS-Python `_copy_structure` from node `sn` into the target structure at
        !> `tprefix` (indexed) whose DD path is `tdd`.
        recursive subroutine copy_structure(sn, sprefix, tprefix, tdd, m)
            type(ids_node_t), intent(in), target :: sn
            character(len=*), intent(in) :: sprefix, tprefix, tdd
            type(path_map_t), intent(inout) :: m
            integer :: i, e, j, handler, cnt
            character(len=:), allocatable :: path, name, tpath, tdd_child, candidate
            type(ids_node_t), pointer :: item
            logical :: as_item

            if (.not. allocated(sn%fields)) return
            do i = 1, size(sn%fields)
                item => sn%fields(i)
                if (item%dd == 0) cycle
                if (.not. has_data(item)) cycle
                path = txt(source%dd%path(item%dd))
                name = txt(source%dd%name(item%dd))
                e = m%find(path)
                if (m%has_path(path)) then
                    if (m%gone(e)) cycle
                    tdd_child = txt(m%target(e))
                    tpath = locate(tprefix, tdd_child)
                else
                    candidate = cat(tdd, name)
                    if (target%dd%node(target%name%str(), candidate) > 0) then
                        tdd_child = candidate
                        tpath = cat(tprefix, name)
                    else
                        ! the node is not in the target: descend into it in place
                        tdd_child = tdd
                        tpath = tprefix
                    end if
                end if
                handler = TC_ABSENT
                if (e > 0) handler = m%type_change(e)
                as_item = .false.
                current_source = sprefix
                if (handler /= TC_ABSENT) then
                    select case (handler)
                    case (TC_STRUCT_AOS)
                        if (source%dd%kind(item%dd) == DD_STRUCTURE) then
                            call fresh(tpath, 1)
                            tpath = tpath // "(1)"
                        else
                            if (size(item%items) /= 1) cycle
                            as_item = .true.
                        end if
                    case (TC_0D_1D)
                        call copy_0d_1d(item, tpath)
                        cycle
                    case (TC_IDENTIFIER)
                        call copy_identifier(item, tpath, tdd_child)
                        cycle
                    case (TC_FLT_INT)
                        call copy_flt_int(item, tpath)
                        cycle
                    case (TC_REMOVE_LAST_COND)
                        call remove_last_conditional(item, tpath)
                        cycle
                    case (TC_REPEAT_FIRST_COND)
                        call repeat_first_conditional(item, path, tpath)
                        cycle
                    case (TC_REMOVE_LAST_CENTRE, TC_REPEAT_LAST_CENTRE)
                        call centreline(item, path, tpath, handler == TC_REMOVE_LAST_CENTRE)
                        cycle
                    case (TC_SOURCE)
                        call source_to_provenance(item, tpath)
                        cycle
                    case (TC_NAME_IDENTIFIER)
                        call name_identifier(item, path, tpath)
                        cycle
                    case (TC_METHOD_IP)
                        call method_to_ip(item, tprefix, path)
                        cycle
                    case default
                        cycle
                    end select
                end if
                if (pulse_schedule_3to4 .and. len(sprefix) == 0) then
                    resampling = .false.
                    select case (name)
                    case ("ids_properties", "code", "time", "event")
                    case default
                        ! IMAS-Python `_pulse_schedule_3to4`: the union of all time bases
                        if (allocated(timebase)) deallocate (timebase)
                        allocate (timebase(0))
                        call collect_times(item)
                        timebase = unique_sorted(timebase)
                        call target%put_flat(cat(tpath, "time"), [int(size(timebase), int64)], status, &
                            reals=timebase)
                        if (.not. status%ok()) return
                        resampling = .true.
                    end select
                end if
                if (as_item) then
                    call copy_structure(item%items(1), cat(sprefix, name) // "(1)", tpath, tdd_child, m)
                else if (source%dd%kind(item%dd) == DD_AOS) then
                    cnt = size(item%items)
                    call fresh(tpath, cnt)
                    if (.not. status%ok()) return
                    do j = 1, cnt
                        call copy_structure(item%items(j), cat(sprefix, name) // "(" // txt(string(j)) &
                            // ")", tpath // "(" // txt(string(j)) // ")", tdd_child, m)
                    end do
                else if (source%dd%kind(item%dd) == DD_STRUCTURE) then
                    call copy_structure(item, cat(sprefix, name), tpath, tdd_child, m)
                else if (resampling .and. on_time(item)) then
                    call put_resampled(item, cat(sprefix, name), tpath)
                else
                    call put_leaf(tpath, item%leaf)
                end if
                if (.not. status%ok()) return
                if (e > 0) then
                    if (m%post(e) > 0) call post_process(m%post(e), tpath)
                end if
                if (len(sprefix) == 0 .and. allocated(timebase)) then
                    deallocate (timebase)
                    resampling = .false.
                end if
            end do
        end subroutine copy_structure

        !> Append the values of every `time` leaf below `n` to `timebase`.
        recursive subroutine collect_times(n)
            type(ids_node_t), intent(in) :: n
            integer :: i

            if (allocated(n%leaf)) then
                if (source%dd%name(n%dd) == "time" .and. allocated(n%leaf%reals)) &
                    timebase = [timebase, n%leaf%reals]
                return
            end if
            if (allocated(n%items)) then
                do i = 1, size(n%items)
                    call collect_times(n%items(i))
                end do
            end if
            if (allocated(n%fields)) then
                do i = 1, size(n%fields)
                    if (n%fields(i)%dd > 0) call collect_times(n%fields(i))
                end do
            end if
        end subroutine collect_times

        pure function unique_sorted(x) result(u)
            real(real64), intent(in) :: x(:)
            real(real64), allocatable :: u(:), s(:)
            real(real64) :: v
            integer :: i, j

            s = x
            do i = 2, size(s)
                v = s(i)
                j = i - 1
                do while (j >= 1)
                    if (s(j) <= v) exit
                    s(j + 1) = s(j)
                    j = j - 1
                end do
                s(j + 1) = v
            end do
            allocate (u(0))
            do i = 1, size(s)
                if (i > 1) then
                    if (s(i) == s(i - 1)) cycle
                end if
                u = [u, s(i)]
            end do
        end function unique_sorted

        !> A real or integer 1-D leaf whose coordinate is a time base.
        logical function on_time(item)
            type(ids_node_t), intent(in) :: item
            type(string_t) :: c

            on_time = .false.
            if (source%dd%rank(item%dd) /= 1) return
            if (.not. (allocated(item%leaf%reals) .or. allocated(item%leaf%ints))) return
            c = source%dd%coordinate(1, item%dd)
            on_time = c == "time" .or. c%ends_with("/time")
        end function on_time

        !> IMAS-Python `_pulse_schedule_resample_callback`: linear interpolation onto
        !> `timebase` (integers take the previous value), constant beyond the ends.
        subroutine put_resampled(item, spath, tpath)
            type(ids_node_t), intent(in) :: item
            character(len=*), intent(in) :: spath, tpath
            type(ids_node_t), pointer :: tnode
            type(string_t) :: c
            real(real64), allocatable :: t(:), y(:), out(:)
            integer :: i, j, n

            c = source%dd%coordinate(1, item%dd)
            tnode => source%leaf(locate(spath, txt(strip_indices(c%str()))))
            n = size(item%leaf%shape)
            if (allocated(item%leaf%reals)) then
                y = item%leaf%reals
            else
                y = real(item%leaf%ints, real64)
            end if
            if (.not. associated(tnode)) then
                call status%set(FORTIO_EFORMAT, spath // " has no time base " // c%str())
                return
            end if
            t = tnode%leaf%reals
            if (size(t) /= size(y)) then
                call status%set(FORTIO_EFORMAT, spath // " has a different size than its time base")
                return
            end if
            if (n /= 1 .or. size(y) == 0) return
            allocate (out(size(timebase)))
            do i = 1, size(timebase)
                if (timebase(i) <= t(1)) then
                    out(i) = y(1)
                else if (timebase(i) >= t(size(t))) then
                    out(i) = y(size(y))
                else
                    j = 1
                    do while (t(j + 1) <= timebase(i))
                        j = j + 1
                    end do
                    if (allocated(item%leaf%ints)) then
                        out(i) = y(j)
                    else if (t(j) == timebase(i)) then
                        out(i) = y(j)
                    else
                        out(i) = y(j) + (y(j + 1) - y(j)) * (timebase(i) - t(j)) / (t(j + 1) - t(j))
                    end if
                end if
            end do
            if (allocated(item%leaf%ints)) then
                call target%put_flat(tpath, [int(size(out), int64)], status, ints=int(out, int32))
            else
                call target%put_flat(tpath, [int(size(out), int64)], status, reals=out)
            end if
        end subroutine put_resampled

        !> Resize the target array of structures to `n` empty elements, as IMAS-Python's
        !> `resize` without `keep` does.
        subroutine fresh(tpath, n)
            character(len=*), intent(in) :: tpath
            integer, intent(in) :: n

            call target%resize(tpath, 0, status)
            if (status%ok()) call target%resize(tpath, n, status)
        end subroutine fresh

        subroutine put_leaf(tpath, leaf)
            character(len=*), intent(in) :: tpath
            type(leaf_t), intent(in) :: leaf

            ! an empty array holds no data, as in IMAS-Python
            if (size(leaf%shape) > 0) then
                if (product(leaf%shape) == 0) return
            end if
            if (allocated(leaf%reals)) then
                call target%put_flat(tpath, leaf%shape, status, reals=leaf%reals)
            else if (allocated(leaf%ints)) then
                call target%put_flat(tpath, leaf%shape, status, ints=leaf%ints)
            else if (allocated(leaf%cplx)) then
                call target%put_flat(tpath, leaf%shape, status, cplx=leaf%cplx)
            else if (allocated(leaf%strs)) then
                call target%put_flat(tpath, leaf%shape, status, strs=leaf%strs)
            end if
        end subroutine put_leaf

        subroutine copy_0d_1d(item, tpath)
            type(ids_node_t), intent(in) :: item
            character(len=*), intent(in) :: tpath
            type(leaf_t) :: l

            l = item%leaf
            if (size(l%shape) == 0) then
                l%shape = [1_int64]
            else if (product(l%shape) == 1) then
                deallocate (l%shape)
                allocate (l%shape(0))
            else
                return
            end if
            call put_leaf(tpath, l)
        end subroutine copy_0d_1d

        subroutine copy_flt_int(item, tpath)
            type(ids_node_t), intent(in) :: item
            character(len=*), intent(in) :: tpath
            integer(int64) :: none(0)

            if (allocated(item%leaf%ints)) then
                call target%put_flat(tpath, none, status, reals=real(item%leaf%ints, real64))
            else if (allocated(item%leaf%reals)) then
                if (real(int(item%leaf%reals(1), int32), real64) == item%leaf%reals(1)) &
                    call target%put_flat(tpath, none, status, ints=int(item%leaf%reals, int32))
            end if
        end subroutine copy_flt_int

        !> INT_1D of identifier indices to an array of identifier structures and back.
        subroutine copy_identifier(item, tpath, tdd_child)
            type(ids_node_t), intent(in) :: item
            character(len=*), intent(in) :: tpath, tdd_child
            integer :: j, k, tnode
            integer(int64) :: none(0)
            integer(int32), allocatable :: idx(:)
            type(string_t) :: file
            type(identifier_t) :: enum
            type(fortio_status_t) :: st
            logical :: known

            if (allocated(item%leaf)) then
                if (size(item%leaf%ints) == 0) return
                call fresh(tpath, size(item%leaf%ints))
                tnode = target%dd%node(target%name%str(), tdd_child)
                file = ""
                if (tnode > 0) file = target%dd%identifier(tnode)
                known = .false.
                if (present(identifier_dir) .and. file%length() > 0) then
                    call enum%load(identifier_dir // "/" // file%str(), file%str(), st)
                    known = st%ok()
                end if
                do j = 1, size(item%leaf%ints)
                    associate (p => tpath // "(" // txt(string(j)) // ")")
                        k = 0
                        if (known) k = findloc(enum%index, item%leaf%ints(j), 1)
                        if (k > 0) then
                            call target%put_flat(p // "/name", none, status, strs=[enum%name(k)])
                            call target%put_flat(p // "/index", none, status, ints=[item%leaf%ints(j)])
                            call target%put_flat(p // "/description", none, status, &
                                strs=[enum%description(k)])
                        else
                            call target%put_flat(p // "/index", none, status, ints=[item%leaf%ints(j)])
                        end if
                    end associate
                end do
            else
                allocate (idx(size(item%items)))
                do j = 1, size(item%items)
                    idx(j) = child_int(item%items(j), "index", -999999999_int32)
                end do
                call target%put_flat(tpath, [size(idx, kind=int64)], status, ints=idx)
            end if
        end subroutine copy_identifier

        !> Integer child `name` of structure `n` (0 when empty).
        integer(int32) function child_int(n, name, empty)
            type(ids_node_t), intent(in) :: n
            character(len=*), intent(in) :: name
            integer(int32), intent(in) :: empty
            integer :: i

            child_int = empty
            if (.not. allocated(n%fields)) return
            do i = 1, size(n%fields)
                if (n%fields(i)%dd == 0) cycle
                if (source%dd%name(n%fields(i)%dd) /= name) cycle
                if (allocated(n%fields(i)%leaf)) then
                    if (allocated(n%fields(i)%leaf%ints)) child_int = n%fields(i)%leaf%ints(1)
                end if
            end do
        end function child_int

        !> Child node `name` of structure `n`, or null.
        function child(n, name) result(c)
            type(ids_node_t), intent(in), target :: n
            character(len=*), intent(in) :: name
            type(ids_node_t), pointer :: c
            integer :: i

            c => null()
            if (.not. allocated(n%fields)) return
            do i = 1, size(n%fields)
                if (n%fields(i)%dd == 0) cycle
                if (source%dd%name(n%fields(i)%dd) == name) c => n%fields(i)
            end do
        end function child

        !> The leaf with its first DD dimension shortened by one, or extended by its
        !> first element (`grow`).
        function first_dim(l, grow) result(r)
            type(leaf_t), intent(in) :: l
            logical, intent(in) :: grow
            type(leaf_t) :: r
            integer(int64) :: n1, rest, i, j
            integer(int64), allocatable :: pick(:)

            r%shape = l%shape
            n1 = l%shape(1)
            rest = product(l%shape) / max(1_int64, n1)
            if (grow) then
                r%shape(1) = n1 + 1
            else
                r%shape(1) = n1 - 1
            end if
            allocate (pick(product(r%shape)))
            do j = 0, rest - 1
                do i = 0, r%shape(1) - 1
                    if (i < n1) then
                        pick(j * r%shape(1) + i + 1) = j * n1 + i + 1
                    else
                        pick(j * r%shape(1) + i + 1) = j * n1 + 1
                    end if
                end do
            end do
            if (allocated(l%reals)) r%reals = l%reals(pick)
            if (allocated(l%ints)) r%ints = l%ints(pick)
            if (allocated(l%cplx)) r%cplx = l%cplx(pick)
            if (allocated(l%strs)) r%strs = l%strs(pick)
        end function first_dim

        logical function numeric_array(l)
            type(leaf_t), intent(in) :: l

            numeric_array = size(l%shape) > 0 .and. .not. allocated(l%strs)
        end function numeric_array

        !> DD 4 to 3 for a contour that repeats its first point when closed.
        subroutine remove_last_conditional(item, tpath)
            type(ids_node_t), intent(in), target :: item
            character(len=*), intent(in) :: tpath
            logical :: closed
            integer :: j, nitems
            character(len=:), allocatable :: closed_path
            integer(int64) :: none(0)

            closed = .true.
            if (source%dd%kind(item%dd) == DD_AOS) then
                do j = 1, size(item%items)
                    if (.not. contour_closed(item%items(j))) closed = .false.
                end do
            else
                closed = contour_closed(item)
            end if
            if (target%dd%node(target%name%str(), target_dd(tpath) // "/closed") > 0) then
                closed_path = tpath // "/closed"
            else
                closed_path = tpath(1:index(tpath, "/", back=.true.)) // "closed"
            end if
            call target%put_flat(closed_path, none, status, ints=[merge(1_int32, 0_int32, closed)])
            if (source%dd%kind(item%dd) == DD_AOS) then
                nitems = size(item%items)
                call fresh(tpath, nitems)
                do j = 1, nitems
                    call copy_children(item%items(j), tpath // "(" // txt(string(j)) // ")", closed, .false.)
                end do
            else
                call copy_children(item, tpath, closed, .false.)
            end if
        end subroutine remove_last_conditional

        logical function contour_closed(n)
            type(ids_node_t), intent(in) :: n
            integer :: i
            integer(int64) :: last

            contour_closed = .true.
            if (.not. allocated(n%fields)) return
            do i = 1, size(n%fields)
                if (n%fields(i)%dd == 0) cycle
                if (.not. allocated(n%fields(i)%leaf)) cycle
                if (source%dd%name(n%fields(i)%dd) == "time") cycle
                associate (l => n%fields(i)%leaf)
                    if (.not. allocated(l%reals)) cycle
                    last = size(l%reals, kind=int64)
                    if (last == 0) cycle
                    if (abs(l%reals(1) - l%reals(last)) > 1e-6_real64 * abs(l%reals(last))) then
                        contour_closed = .false.
                        return
                    end if
                end associate
            end do
        end function contour_closed

        !> Copy the filled children of `n` into `tpath`; numeric arrays other than time
        !> lose their last point (`grow` false) or repeat their first (`grow` true) when
        !> `closed`.
        subroutine copy_children(n, tpath, closed, grow)
            type(ids_node_t), intent(in) :: n
            character(len=*), intent(in) :: tpath
            logical, intent(in) :: closed, grow
            integer :: i
            character(len=:), allocatable :: nm

            if (.not. allocated(n%fields)) return
            do i = 1, size(n%fields)
                if (n%fields(i)%dd == 0) cycle
                if (.not. allocated(n%fields(i)%leaf)) cycle
                nm = txt(source%dd%name(n%fields(i)%dd))
                if (grow) then
                    if (nm == "closed") cycle
                    if (len(nm) >= 12) then
                        if (nm(len(nm) - 11:) == "_error_index") cycle
                    end if
                end if
                if (closed .and. nm /= "time" .and. numeric_array(n%fields(i)%leaf)) then
                    call put_leaf(cat(tpath, nm), first_dim(n%fields(i)%leaf, grow))
                else
                    call put_leaf(cat(tpath, nm), n%fields(i)%leaf)
                end if
            end do
        end subroutine copy_children

        !> DD path of an indexed target path.
        function target_dd(tpath) result(p)
            character(len=*), intent(in) :: tpath
            character(len=:), allocatable :: p
            integer :: i
            logical :: skip

            p = ""
            skip = .false.
            do i = 1, len(tpath)
                if (tpath(i:i) == "(") skip = .true.
                if (.not. skip) p = p // tpath(i:i)
                if (tpath(i:i) == ")") skip = .false.
            end do
        end function target_dd

        !> DD 3 to 4: repeat the first point of a closed contour.
        subroutine repeat_first_conditional(item, path, tpath)
            type(ids_node_t), intent(in), target :: item
            character(len=*), intent(in) :: path, tpath
            type(ids_node_t), pointer :: c
            logical :: closed
            integer :: j
            character(len=:), allocatable :: sibling

            ! an unset `closed` counts as closed, as bool() of IMAS-Python's empty integer
            closed = .true.
            c => null()
            if (source%dd%kind(item%dd) /= DD_AOS) c => child(item, "closed")
            if (associated(c)) then
                if (allocated(c%leaf)) closed = c%leaf%ints(1) /= 0
            else
                sibling = path(1:index(path, "/", back=.true.)) // "closed"
                closed = source_int_near(path, sibling) /= 0
            end if
            if (source%dd%kind(item%dd) == DD_AOS) then
                call fresh(tpath, size(item%items))
                do j = 1, size(item%items)
                    call copy_children(item%items(j), tpath // "(" // txt(string(j)) // ")", closed, .true.)
                end do
            else
                call copy_children(item, tpath, closed, .true.)
            end if
        end subroutine repeat_first_conditional

        !> Integer value of the source node at DD path `want`, a sibling of the node at
        !> `path` in the instance being copied (taken from `current_prefix`).
        integer(int32) function source_int_near(path, want)
            character(len=*), intent(in) :: path, want
            integer(int32) :: v

            source_int_near = 1
            call source%get_scalar(locate(current_source, want), v, status)
            if (status%ok()) then
                source_int_near = v
            end if
            call status%clear()
            if (len(path) < 0) source_int_near = 0
        end function source_int_near

        !> DD 3 and 4 differ by one thickness point of an open annular centreline.
        subroutine centreline(item, path, tpath, to4)
            type(ids_node_t), intent(in) :: item
            character(len=*), intent(in) :: path, tpath
            logical, intent(in) :: to4
            integer(int32) :: closed
            type(leaf_t) :: l
            character(len=:), allocatable :: parent

            parent = path(1:index(path, "/", back=.true.))
            if (to4) then
                call source%get_scalar(locate(current_source, parent // "centreline/closed"), closed, status)
            else
                call target%get_scalar(locate(tpath, parent // "centreline/closed"), closed, status)
            end if
            if (.not. status%ok()) then
                call status%clear()
                closed = 1
            end if
            l = item%leaf
            if (closed == 0) l = first_dim(item%leaf, .not. to4)
            if (closed == 0 .and. .not. to4) then
                ! DD 4 to 3 repeats the last point instead of the first
                l%reals(size(l%reals)) = item%leaf%reals(size(item%leaf%reals))
            end if
            call put_leaf(tpath, l)
        end subroutine centreline

        subroutine source_to_provenance(item, tpath)
            type(ids_node_t), intent(in) :: item
            character(len=*), intent(in) :: tpath
            integer(int64) :: none(0)

            if (target%count(tpath // "/node") > 0) return
            call target%resize(tpath // "/node", 1, status)
            call target%resize(tpath // "/node(1)/reference", 1, status)
            call target%put_flat(tpath // "/node(1)/reference(1)/name", none, status, &
                strs=item%leaf%strs)
        end subroutine source_to_provenance

        subroutine name_identifier(item, path, tpath)
            type(ids_node_t), intent(in) :: item
            character(len=*), intent(in) :: path, tpath
            type(string_t) :: ident
            character(len=:), allocatable :: id_path

            call put_leaf(tpath, item%leaf)
            id_path = locate(current_source, path(1:index(path, "/", back=.true.)) // "identifier")
            call source%get(id_path, ident, status)
            if (.not. status%ok()) then
                call status%clear()
                ident = ""
            end if
            if (ident%length() == 0) &
                call put_leaf(tpath(1:index(tpath, "/", back=.true.)) // "name", item%leaf)
        end subroutine name_identifier

        subroutine method_to_ip(item, tprefix, path)
            type(ids_node_t), intent(in), target :: item
            character(len=*), intent(in) :: tprefix, path
            type(ids_node_t), pointer :: nm, ip, d
            integer :: j
            character(len=:), allocatable :: p

            if (size(item%items) == 0) return
            call fresh(cat(tprefix, "ip"), size(item%items))
            do j = 1, size(item%items)
                p = cat(tprefix, "ip(" // txt(string(j)) // ")")
                nm => child(item%items(j), "name")
                if (associated(nm)) then
                    if (allocated(nm%leaf)) call put_leaf(p // "/method_name", nm%leaf)
                end if
                ip => child(item%items(j), "ip")
                if (.not. associated(ip)) cycle
                d => child(ip, "data")
                if (associated(d)) then
                    if (allocated(d%leaf)) call put_leaf(p // "/data", d%leaf)
                end if
                d => child(ip, "time")
                if (associated(d)) then
                    if (allocated(d%leaf)) call put_leaf(p // "/time", d%leaf)
                end if
            end do
            if (len(path) < 0) return
        end subroutine method_to_ip

        subroutine post_process(code, tpath)
            integer, intent(in) :: code
            character(len=*), intent(in) :: tpath
            type(ids_node_t), pointer :: n
            integer :: i
            type(leaf_t) :: l
            integer(int64) :: n0, n1, a, b

            select case (code)
            case (PP_COCOS)
                n => target%leaf(tpath)
                if (.not. associated(n)) then
                    n => target%leaf(tpath // "/data")
                    if (target%name /= "magnetics") return
                end if
                if (.not. associated(n)) return
                if (allocated(n%leaf%reals)) n%leaf%reals = -n%leaf%reals
                if (allocated(n%leaf%ints)) n%leaf%ints = -n%leaf%ints
                if (allocated(n%leaf%cplx)) n%leaf%cplx = -n%leaf%cplx
            case (PP_REMOVE_LAST, PP_REPEAT_FIRST)
                n => node_at(tpath)
                if (.not. associated(n)) return
                if (.not. allocated(n%fields)) return
                do i = 1, size(n%fields)
                    if (.not. allocated(n%fields(i)%leaf)) cycle
                    if (size(n%fields(i)%leaf%shape) == 0) cycle
                    l = first_dim(n%fields(i)%leaf, code == PP_REPEAT_FIRST)
                    if (product(l%shape) == 0) then
                        deallocate (n%fields(i)%leaf)
                        cycle
                    end if
                    call move_alloc(l%shape, n%fields(i)%leaf%shape)
                    if (allocated(l%reals)) call move_alloc(l%reals, n%fields(i)%leaf%reals)
                    if (allocated(l%ints)) call move_alloc(l%ints, n%fields(i)%leaf%ints)
                    if (allocated(l%cplx)) call move_alloc(l%cplx, n%fields(i)%leaf%cplx)
                    if (allocated(l%strs)) call move_alloc(l%strs, n%fields(i)%leaf%strs)
                end do
            case (PP_CIRCUIT_3TO4)
                n => target%leaf(tpath)
                if (.not. associated(n)) return
                n0 = n%leaf%shape(1)
                n1 = n%leaf%shape(2)
                if (mod(n1, 2_int64) /= 0) return
                allocate (l%ints(n0 * (n1 / 2)))
                do b = 0, n1 / 2 - 1
                    do a = 0, n0 - 1
                        l%ints(b * n0 + a + 1) = n%leaf%ints(2 * b * n0 + a + 1) - &
                            n%leaf%ints((2 * b + 1) * n0 + a + 1)
                    end do
                end do
                n%leaf%shape = [n0, n1 / 2]
                call move_alloc(l%ints, n%leaf%ints)
            case (PP_CIRCUIT_4TO3)
                n => target%leaf(tpath)
                if (.not. associated(n)) return
                n0 = n%leaf%shape(1)
                n1 = n%leaf%shape(2)
                allocate (l%ints(n0 * 2 * n1))
                do b = 0, n1 - 1
                    do a = 0, n0 - 1
                        l%ints(2 * b * n0 + a + 1) = merge(1, 0, n%leaf%ints(b * n0 + a + 1) == 1)
                        l%ints((2 * b + 1) * n0 + a + 1) = merge(1, 0, n%leaf%ints(b * n0 + a + 1) == -1)
                    end do
                end do
                n%leaf%shape = [n0, 2 * n1]
                call move_alloc(l%ints, n%leaf%ints)
            end select
        end subroutine post_process

        !> Target node at an indexed path (a structure), or null.
        function node_at(tpath) result(n)
            character(len=*), intent(in) :: tpath
            type(ids_node_t), pointer :: n

            n => target%node_pointer(tpath)
        end function node_at

        !> DD 3 boundary_separatrix and boundary_secondary_separatrix to the DD 4
        !> contour_tree of every time slice (IMAS-Python `_equilibrium_boundary_3to4`).
        subroutine boundary_3to4()
            integer :: t, nt, nodes, nx, j, k
            real(real64), allocatable :: psi_axis, psi_boundary, r, z, psi_sep, psi_sec
            integer(int32) :: btype
            character(len=:), allocatable :: s3, s4, nd
            logical :: axis_minimum
            integer(int64) :: none(0)
            type(ids_node_t), pointer :: l

            nt = source%count("time_slice")
            do t = 1, nt
                s3 = "time_slice(" // txt(string(t)) // ")"
                s4 = s3
                if (.not. get_real(s3 // "/global_quantities/psi_axis", psi_axis)) cycle
                nodes = 1
                if (get_real(s3 // "/boundary_separatrix/psi", psi_sep)) then
                    nodes = 2
                    if (get_real(s3 // "/boundary_secondary_separatrix/psi", psi_sec)) nodes = 3
                end if
                nd = s4 // "/contour_tree/node"
                call fresh(nd, nodes)
                ! IMAS-Python compares with the empty value -9e40 when psi_boundary is unset
                if (.not. get_real(s3 // "/global_quantities/psi_boundary", psi_boundary)) &
                    psi_boundary = -9.0e40_real64
                axis_minimum = -psi_axis < -psi_boundary
                call put_i(nd // "(1)/critical_type", merge(0, 2, axis_minimum))
                if (get_real(s3 // "/global_quantities/magnetic_axis/r", r)) call put_r(nd // "(1)/r", r)
                if (get_real(s3 // "/global_quantities/magnetic_axis/z", z)) call put_r(nd // "(1)/z", z)
                call put_r(nd // "(1)/psi", -psi_axis)
                if (nodes >= 2) then
                    l => source%leaf(s3 // "/boundary_separatrix/type")
                    btype = -1
                    if (associated(l)) then
                        if (allocated(l%leaf%ints)) then
                            if (size(l%leaf%ints) > 0) btype = l%leaf%ints(1)
                        end if
                    end if
                    if (btype == 0) then
                        call put_i(nd // "(2)/critical_type", merge(2, 0, axis_minimum))
                        if (get_real(s3 // "/boundary_separatrix/active_limiter_point/r", r)) &
                            call put_r(nd // "(2)/r", r)
                        if (get_real(s3 // "/boundary_separatrix/active_limiter_point/z", z)) &
                            call put_r(nd // "(2)/z", z)
                    else
                        call put_i(nd // "(2)/critical_type", 1)
                        nx = source%count(s3 // "/boundary_separatrix/x_point")
                        if (nx > 0) then
                            if (get_real(s3 // "/boundary_separatrix/x_point(1)/r", r)) call put_r(nd // "(2)/r", r)
                            if (get_real(s3 // "/boundary_separatrix/x_point(1)/z", z)) call put_r(nd // "(2)/z", z)
                        end if
                        do j = 2, nx
                            k = target%count(nd) + 1
                            call target%resize(nd, k, status)
                            call put_i(nd // "(" // txt(string(k)) // ")/critical_type", 1)
                            if (get_real(s3 // "/boundary_separatrix/x_point(" // txt(string(j)) // ")/r", r)) &
                                call put_r(nd // "(" // txt(string(k)) // ")/r", r)
                            if (get_real(s3 // "/boundary_separatrix/x_point(" // txt(string(j)) // ")/z", z)) &
                                call put_r(nd // "(" // txt(string(k)) // ")/z", z)
                            call put_r(nd // "(" // txt(string(k)) // ")/psi", -psi_sep)
                        end do
                    end if
                    call put_r(nd // "(2)/psi", -psi_sep)
                    l => source%leaf(s3 // "/boundary_separatrix/outline/r")
                    if (associated(l)) call put_leaf(nd // "(2)/levelset/r", l%leaf)
                    l => source%leaf(s3 // "/boundary_separatrix/outline/z")
                    if (associated(l)) call put_leaf(nd // "(2)/levelset/z", l%leaf)
                end if
                if (nodes >= 3) then
                    call put_i(nd // "(3)/critical_type", 1)
                    nx = source%count(s3 // "/boundary_secondary_separatrix/x_point")
                    if (nx > 0) then
                        if (get_real(s3 // "/boundary_secondary_separatrix/x_point(1)/r", r)) &
                            call put_r(nd // "(3)/r", r)
                        if (get_real(s3 // "/boundary_secondary_separatrix/x_point(1)/z", z)) &
                            call put_r(nd // "(3)/z", z)
                        do j = 2, nx
                            k = target%count(nd) + 1
                            call target%resize(nd, k, status)
                            call put_i(nd // "(" // txt(string(k)) // ")/critical_type", 1)
                            if (get_real(s3 // "/boundary_secondary_separatrix/x_point(" // txt(string(j)) &
                                // ")/r", r)) call put_r(nd // "(" // txt(string(k)) // ")/r", r)
                            if (get_real(s3 // "/boundary_secondary_separatrix/x_point(" // txt(string(j)) &
                                // ")/z", z)) call put_r(nd // "(" // txt(string(k)) // ")/z", z)
                            call put_r(nd // "(" // txt(string(k)) // ")/psi", -psi_sec)
                        end do
                    end if
                    call put_r(nd // "(3)/psi", -psi_sec)
                    l => source%leaf(s3 // "/boundary_secondary_separatrix/outline/r")
                    if (associated(l)) call put_leaf(nd // "(3)/levelset/r", l%leaf)
                    l => source%leaf(s3 // "/boundary_secondary_separatrix/outline/z")
                    if (associated(l)) call put_leaf(nd // "(3)/levelset/z", l%leaf)
                end if
            end do
            if (size(none) < 0) return
        end subroutine boundary_3to4

        logical function get_real(path, v)
            character(len=*), intent(in) :: path
            real(real64), allocatable, intent(inout) :: v
            type(ids_node_t), pointer :: l

            get_real = .false.
            l => source%leaf(path)
            if (.not. associated(l)) return
            if (.not. allocated(l%leaf%reals)) return
            if (size(l%leaf%reals) == 0) return
            v = l%leaf%reals(1)
            get_real = .true.
        end function get_real

        subroutine put_r(path, v)
            character(len=*), intent(in) :: path
            real(real64), intent(in) :: v
            integer(int64) :: none(0)

            call target%put_flat(path, none, status, reals=[v])
        end subroutine put_r

        subroutine put_i(path, v)
            character(len=*), intent(in) :: path
            integer, intent(in) :: v
            integer(int64) :: none(0)

            call target%put_flat(path, none, status, ints=[int(v, int32)])
        end subroutine put_i

    end subroutine convert_ids

    ! ------------------------------------------------------------------ identifiers

    !> Read an identifier enumeration (`<int name= description=>index</int>`).
    subroutine identifier_load(this, path, file, status)
        class(identifier_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        !> The name the DD uses in `doc_identifier`, e.g. utilities/coordinate_identifier.xml.
        character(len=*), intent(in) :: file
        type(fortio_status_t), intent(inout) :: status
        type(xml_reader_t) :: xml
        integer :: event
        type(string_t) :: name, description, text
        logical :: ok

        this%file = file
        allocate (this%index(0), this%name(0), this%description(0))
        call xml%open_file(path, status)
        if (.not. status%ok()) return
        do
            event = xml%next()
            if (event == XML_EOF) exit
            if (event == XML_ERROR) then
                status = xml%status()
                return
            end if
            if (event /= XML_START) cycle
            if (.not. xml%is("int")) cycle
            name = xml%attribute("name")
            description = xml%attribute("description")
            event = xml%next()
            if (event /= XML_TEXT) cycle
            text = xml%text()
            text = text%strip()
            this%index = [this%index, int(text%to_int(ok))]
            this%name = [this%name, name]
            this%description = [this%description, description]
        end do
    end subroutine identifier_load

end module fortimas_convert
