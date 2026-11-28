!> IDSs in IMAS netCDF files, following the IMAS conventions for the netCDF data format
!> (IMAS-Python documentation, "IMAS conventions for the netCDF data format").
!>
!> Every IDS occurrence is a group `<ids>/<occurrence>`. Arrays of structures are
!> tensorized: their indices become leading dimensions, missing data take the netCDF
!> default fill values, and `<variable>:shape` records the shapes of sparse data.
!> Dimension names follow the Data Dictionary coordinates as IMAS-Python derives them.
module fortimas_netcdf
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use fortio_status, only: fortio_status_t, FORTIO_ENOTFOUND, FORTIO_EFORMAT, FORTIO_ENOTSUP
    use fortio_string, only: string_t, string, join, assignment(=), operator(//), &
        operator(==), operator(/=), operator(<), len
    use fortio_h5read, only: h5_reader_t, h5_type_t, H5_STRING, H5_VLEN, H5_INTEGER, H5_FLOAT
    use fortio_h5write, only: h5_writer_t
    use fortimas_map, only: map_t
    use fortimas_dd, only: dd_t, DD_IDS, DD_STRUCTURE, DD_AOS, DD_STR, DD_INT, DD_FLT, DD_CPX
    use fortimas_ids, only: ids_t, ids_node_t
    implicit none
    private

    real(real64), parameter :: FILL_FLT = 9.969209968386869e36_real64
    integer(int32), parameter :: FILL_INT = -2147483647_int32
    character(len=*), parameter :: COMPLEX_TYPE = "/_PFNC_DOUBLE_COMPLEX_TYPE"
    character(len=*), parameter :: NON_COORD = "_nc4_non_coord_"
    character(len=*), parameter :: DIM_ONLY = "This is a netCDF dimension but not a netCDF variable."
    character(len=*), parameter :: SUFFIX = "ijklmn"

    type :: names_t
        type(string_t), allocatable :: v(:)
    end type names_t

    !> NetCDF dimensions and auxiliary coordinates of every node of one IDS.
    type, public :: nc_meta_t
        type(dd_t), pointer :: dd => null()
        integer :: root = 0
        integer, allocatable :: order(:)
        integer, allocatable :: aos(:)
        logical, allocatable :: has_dims(:)
        type(names_t), allocatable :: dims(:)
        type(names_t), allocatable :: coords(:)
        type(map_t) :: time_dims
        type(map_t) :: time_coords
    contains
        procedure :: build => meta_build
        procedure :: dimensions => meta_dimensions
        procedure :: coordinates => meta_coordinates
    end type nc_meta_t

    type :: instance_t
        integer, allocatable :: index(:)
        type(ids_node_t), pointer :: node => null()
    end type instance_t

    type :: filled_t
        integer :: dd = 0
        type(instance_t), allocatable :: items(:)
        integer :: n = 0
    end type filled_t

    public :: write_ids, read_ids

contains

    function txt(x) result(c)
        type(string_t), intent(in) :: x
        character(len=:), allocatable :: c

        c = x%str()
    end function txt

    ! ================================================================== metadata

    function dotted(path) result(d)
        type(string_t), intent(in) :: path
        type(string_t) :: d

        d = path%replace("/", ".")
    end function dotted

    !> Referenced nodes and exact size of a DD coordinate specification.
    subroutine coordinate_refs(dd, ids, spec, refs, size_bound)
        type(dd_t), intent(in) :: dd
        character(len=*), intent(in) :: ids
        type(string_t), intent(in) :: spec
        integer, allocatable, intent(out) :: refs(:)
        integer, intent(out) :: size_bound
        type(string_t) :: s
        type(string_t), allocatable :: parts(:)
        integer :: k, node
        logical :: ok

        allocate (refs(0))
        size_bound = 0
        if (len(spec) == 0) return
        s = spec
        parts = s%split(" OR ")
        do k = 1, size(parts)
            s = parts(k)%strip()
            if (s%starts_with("1...")) then
                s = s%slice(5)
                if (s /= "N") then
                    size_bound = int(s%to_int(ok))
                    if (.not. ok) size_bound = 0
                end if
            else if (s%starts_with("IDS:") .or. len(s) == 0) then
                cycle
            else
                node = dd%node(ids, s%str())
                if (node > 0) refs = [refs, node]
            end if
        end do
    end subroutine coordinate_refs

    subroutine meta_build(this, dd, ids)
        class(nc_meta_t), intent(inout) :: this
        type(dd_t), target, intent(in) :: dd
        character(len=*), intent(in) :: ids
        type(names_t), allocatable :: ut(:), dim_coords(:)
        logical, allocatable :: has_ut(:)
        integer, allocatable :: p_node(:), p_dim(:), c_node(:), c_dim(:)
        integer, allocatable :: alt_of(:), alt_node(:)
        type(map_t) :: dim_index
        integer :: n, i, k, node, np, progress, a, dimidx
        type(string_t) :: dname

        this%dd => dd
        this%root = dd%ids_root(ids)
        n = dd%count
        allocate (this%order(0), this%aos(n), this%has_dims(n), this%dims(n), this%coords(n))
        allocate (ut(n), has_ut(n), dim_coords(0))
        allocate (p_node(0), p_dim(0), c_node(0), c_dim(0), alt_of(0), alt_node(0))
        this%aos = 0
        has_ut = .false.
        call parse(this%root, 0, 0)
        ! merge alternative coordinates into the dimension of their main coordinate
        do k = 1, size(alt_of)
            a = alt_node(k)
            if (.not. has_ut(a) .or. .not. has_ut(alt_of(k))) cycle
            if (size(ut(a)%v) /= 1) cycle
            if (len(ut(a)%v(1)) > 0) then
                ut(a)%v(1) = ""
                call add_pending(a, 1, alt_of(k), 1)
            end if
            dname = ut(alt_of(k))%v(1)
            if (len(dname) > 0) call add_coordinate(dname, dotted(dd%path(a)))
        end do
        ! resolve dimensions shared with other quantities
        np = size(p_node)
        do
            progress = 0
            do k = 1, size(p_node)
                if (p_node(k) == 0) cycle
                if (.not. has_ut(c_node(k))) cycle
                if (c_dim(k) > size(ut(c_node(k))%v)) cycle
                if (len(ut(c_node(k))%v(c_dim(k))) == 0) cycle
                ut(p_node(k))%v(p_dim(k)) = ut(c_node(k))%v(c_dim(k))
                p_node(k) = 0
                progress = progress + 1
            end do
            if (progress == 0) exit
        end do
        do k = 1, size(p_node)
            ! an unresolvable reference keeps a dimension of its own
            if (p_node(k) == 0) cycle
            ut(p_node(k))%v(p_dim(k)) = dotted(dd%path(p_node(k))) // ":" // SUFFIX(p_dim(k):p_dim(k))
        end do
        ! tensorize: prepend the dimensions of the nearest array of structures
        this%has_dims = has_ut
        do k = 1, size(this%order)
            node = this%order(k)
            if (.not. has_ut(node)) cycle
            allocate (this%dims(node)%v(0), this%coords(node)%v(0))
            if (this%aos(node) > 0) then
                this%dims(node)%v = this%dims(this%aos(node))%v
                this%coords(node)%v = this%coords(this%aos(node))%v
            end if
            this%dims(node)%v = [this%dims(node)%v, ut(node)%v]
            do i = 1, size(ut(node)%v)
                if (i > 6) exit
                if (.not. has_reference(node, i)) cycle
                dimidx = dim_index%get(ut(node)%v(i)%str())
                if (dimidx > 0) this%coords(node)%v = [this%coords(node)%v, dim_coords(dimidx)%v]
            end do
            if (dd%kind(node) == DD_AOS) this%coords(node)%v = [this%coords(node)%v, labels(node)]
        end do
        ! time coordinate names: time dimensions without their suffix
        do k = 1, size(this%order)
            node = this%order(k)
            if (.not. has_ut(node)) cycle
            do i = 1, size(this%dims(node)%v)
                if (this%time_dims%get(this%dims(node)%v(i)%str()) > 0) then
                    dname = this%dims(node)%v(i)
                    a = dname%find(":")
                    if (a > 0) dname = dname%slice(1, a - 1)
                    call this%time_coords%set(dname%str(), 1)
                end if
            end do
        end do

    contains

        recursive subroutine parse(parent, parent_aos, level)
            integer, intent(in) :: parent, parent_aos, level
            integer :: c

            c = dd%first_child(parent)
            do while (c /= 0)
                this%order = [this%order, c]
                if (parent_aos > 0) this%aos(c) = parent_aos
                if (dd%kind(c) == DD_STRUCTURE) then
                    call parse(c, parent_aos, level)
                else if (dd%rank(c) > 0) then
                    call parse_dimensions(c, level)
                    if (dd%kind(c) == DD_AOS) call parse(c, c, level + 1)
                else if (parent_aos > 0) then
                    has_ut(c) = .true.
                    allocate (ut(c)%v(0))
                end if
                c = dd%next_sibling(c)
            end do
        end subroutine parse

        subroutine parse_dimensions(node, level)
            integer, intent(in) :: node, level
            integer :: i, bound, main, j
            integer, allocatable :: refs(:), same(:)
            type(string_t) :: path, name, coord_path, label
            type(string_t), allocatable :: coordinates(:), alt_parts(:)
            type(string_t) :: alternative
            logical :: is_time

            path = dd%path(node)
            has_ut(node) = .true.
            allocate (ut(node)%v(dd%rank(node)))
            if (path%ends_with("_error_upper") .or. path%ends_with("_error_lower")) then
                coord_path = path%slice(1, -13)
                main = dd%node(ids, coord_path%str())
                do i = 1, dd%rank(node)
                    ut(node)%v(i) = ""
                    if (main > 0) call add_pending(node, i, main, i)
                end do
                return
            end if
            do i = 1, dd%rank(node)
                name = ""
                call coordinate_refs(dd, ids, dd%coordinate(i, node), refs, bound)
                if (size(refs) > 0) then
                    coord_path = dd%path(refs(1))
                    if (coord_path%starts_with(txt(path // "/"))) then
                        name = dotted(coord_path)
                        is_time = refs_time(refs)
                        coordinates = [name]
                    else
                        main = handle_alternatives(refs)
                        call add_pending(node, i, main, 1)
                    end if
                else
                    call coordinate_refs(dd, ids, dd%same_as(i, node), same, bound)
                    if (size(same) > 0) then
                        main = handle_alternatives(same)
                        call add_pending(node, i, main, i)
                    else
                        name = dotted(path)
                        coordinates = [name]
                        if (level + dd%rank(node) /= 1 .or. dd%kind(node) == DD_AOS) then
                            name = name // ":" // SUFFIX(i:i)
                        end if
                        is_time = dd%name(node) == "time"
                        if (dd%kind(node) == DD_AOS) coordinates = labels(node)
                    end if
                end if
                ut(node)%v(i) = name
                if (len(name) > 0) then
                    if (is_time) call this%time_dims%set(name%str(), 1)
                    call set_coordinates(name, coordinates)
                end if
            end do
            alternative = dd%alternative(node)
            if (len(alternative) > 0) then
                alt_parts = alternative%split(";")
                do j = 1, size(alt_parts)
                    label = alt_parts(j)%strip()
                    main = dd%node(ids, label%str())
                    if (main == 0) cycle
                    alt_of = [alt_of, node]
                    alt_node = [alt_node, main]
                    if (len(name) > 0) call add_coordinate(name, dotted(dd%path(main)))
                end do
            end if
        end subroutine parse_dimensions

        logical function refs_time(refs)
            integer, intent(in) :: refs(:)
            integer :: k

            refs_time = .false.
            do k = 1, size(refs)
                if (dd%name(refs(k)) == "time") refs_time = .true.
            end do
        end function refs_time

        integer function handle_alternatives(refs)
            integer, intent(in) :: refs(:)
            integer :: k

            handle_alternatives = refs(1)
            do k = 2, size(refs)
                alt_of = [alt_of, refs(1)]
                alt_node = [alt_node, refs(k)]
            end do
        end function handle_alternatives

        subroutine add_pending(node, idim, coord, cdim)
            integer, intent(in) :: node, idim, coord, cdim

            p_node = [p_node, node]
            p_dim = [p_dim, idim]
            c_node = [c_node, coord]
            c_dim = [c_dim, cdim]
        end subroutine add_pending

        subroutine set_coordinates(name, coordinates)
            type(string_t), intent(in) :: name
            type(string_t), intent(in) :: coordinates(:)
            integer :: idx

            idx = dim_index%get(name%str())
            if (idx == 0) then
                dim_coords = [dim_coords, names_t(coordinates)]
                call dim_index%set(name%str(), size(dim_coords))
            else
                dim_coords(idx)%v = coordinates
            end if
        end subroutine set_coordinates

        subroutine add_coordinate(name, coordinate)
            type(string_t), intent(in) :: name, coordinate
            integer :: idx

            idx = dim_index%get(name%str())
            if (idx == 0) then
                call set_coordinates(name, [coordinate])
            else if (.not. any(dim_coords(idx)%v == coordinate)) then
                dim_coords(idx)%v = [dim_coords(idx)%v, coordinate]
            end if
        end subroutine add_coordinate

        logical function has_reference(node, i)
            integer, intent(in) :: node, i
            integer, allocatable :: refs(:)
            integer :: bound

            call coordinate_refs(dd, ids, dd%coordinate(i, node), refs, bound)
            has_reference = size(refs) > 0
        end function has_reference

        function labels(node) result(out)
            integer, intent(in) :: node
            type(string_t), allocatable :: out(:)
            integer :: c

            allocate (out(0))
            c = dd%first_child(node)
            do while (c /= 0)
                if (dd%kind(c) == DD_STR .and. dd%rank(c) == 0) then
                    if (dd%name(c) == "name" .or. dd%name(c) == "identifier" .or. &
                        dd%name(c) == "label") out = [out, dotted(dd%path(c))]
                end if
                c = dd%next_sibling(c)
            end do
        end function labels

    end subroutine meta_build

    !> NetCDF dimensions of `node`; with homogeneous time all time dimensions are `time`.
    function meta_dimensions(this, node, homogeneous) result(dims)
        class(nc_meta_t), intent(in) :: this
        integer, intent(in) :: node
        logical, intent(in) :: homogeneous
        type(string_t), allocatable :: dims(:)
        integer :: i

        allocate (dims(0))
        if (node == 0) return
        if (.not. this%has_dims(node)) return
        dims = this%dims(node)%v
        if (.not. homogeneous) return
        do i = 1, size(dims)
            if (this%time_dims%get(dims(i)%str()) > 0) dims(i) = "time"
        end do
    end function meta_dimensions

    function meta_coordinates(this, node, homogeneous) result(coords)
        class(nc_meta_t), intent(in) :: this
        integer, intent(in) :: node
        logical, intent(in) :: homogeneous
        type(string_t), allocatable :: coords(:)
        integer :: i

        allocate (coords(0))
        if (node == 0) return
        if (.not. allocated(this%coords(node)%v)) return
        coords = this%coords(node)%v
        if (.not. homogeneous) return
        do i = 1, size(coords)
            if (this%time_coords%get(coords(i)%str()) > 0) coords(i) = "time"
        end do
    end function meta_coordinates

    ! ================================================================== writing

    !> Write `ids` as occurrence `occurrence` into the netCDF file being written by `h5`.
    subroutine write_ids(h5, ids, occurrence, status)
        type(h5_writer_t), intent(inout) :: h5
        type(ids_t), intent(inout), target :: ids
        integer, intent(in) :: occurrence
        type(fortio_status_t), intent(inout) :: status
        type(nc_meta_t) :: meta
        type(filled_t), allocatable :: filled(:)
        type(map_t) :: slot, dim_size, written
        type(string_t), allocatable :: dim_names(:), dims(:), coords(:), keep(:)
        integer(int64), allocatable :: sizes(:), full(:), shapes(:), dsize(:)
        integer :: nfilled, k, j, node, ndim, naos, ht, i
        type(string_t) :: group, var, attr, text
        type(dd_t), pointer :: dd
        logical :: homogeneous, sparse, complex_done
        integer(int32) :: ht_value
        type(string_t), allocatable :: later_paths(:)
        type(names_t), allocatable :: later_dims(:)

        dd => ids%dd
        call meta%build(dd, ids%name%str())
        call ids%put("ids_properties/version_put/data_dictionary", dd%version%str(), status)
        call ids%put("ids_properties/version_put/access_layer", "N/A", status)
        call ids%put("ids_properties/version_put/access_layer_language", "fortimas 0.1.0", status)
        call status%clear()
        homogeneous = .false.
        call ids%get_scalar("ids_properties/homogeneous_time", ht_value, status)
        if (status%ok()) homogeneous = ht_value == 1
        call status%clear()
        group = "/" // ids%name // "/" // string(occurrence)
        call h5%create_group(group%str(), status)
        if (.not. status%ok()) return
        call h5%attribute("/", "Conventions", "IMAS", status)
        call h5%attribute("/", "data_dictionary_version", dd%version%str(), status)

        ! collect filled nodes with their array-of-structure indices (from 0)
        allocate (filled(64), dim_names(0), sizes(0), later_paths(0), later_dims(0))
        nfilled = 0
        call collect(ids%root, [integer ::])
        call order_by_dd(filled(1:nfilled))
        ! dimension sizes: the largest extent over all instances
        do k = 1, nfilled
            node = filled(k)%dd
            ndim = dd%rank(node)
            if (ndim == 0) cycle
            dims = meta%dimensions(node, homogeneous)
            do j = 1, filled(k)%n
                full = node_shape(filled(k)%items(j)%node, node)
                do i = 1, ndim
                    call grow_dim(dims(size(dims) - ndim + i), full(i))
                end do
            end do
        end do
        do k = 1, nfilled
            call written%set(txt(dotted(dd%path(filled(k)%dd))), 1)
        end do
        complex_done = .false.
        do k = 1, nfilled
            node = filled(k)%dd
            ndim = dd%rank(node)
            dims = meta%dimensions(node, homogeneous)
            var = group // "/" // dataset_name(node, dims)
            naos = size(dims) - ndim
            if (dd%kind(node) == DD_AOS) naos = size(dims) - 1
            ! shapes and sparsity
            sparse = .false.
            if (allocated(shapes)) deallocate (shapes)
            if (dd%kind(node) /= DD_STRUCTURE) then
                dsize = [(dim_value(dims(i)), i=1, size(dims))]
                if (ndim > 0) then
                    full = dsize(size(dsize) - ndim + 1:)
                    allocate (shapes(product(dsize(1:naos)) * ndim))
                    shapes = 0
                    do j = 1, filled(k)%n
                        shapes(c_offset(filled(k)%items(j)%index, dsize(1:naos)) * ndim + 1: &
                            c_offset(filled(k)%items(j)%index, dsize(1:naos)) * ndim + ndim) = &
                            node_shape(filled(k)%items(j)%node, node)
                    end do
                    do j = 0, size(shapes) / ndim - 1
                        if (any(shapes(j * ndim + 1:j * ndim + ndim) /= full)) sparse = .true.
                    end do
                else if (naos > 0) then
                    sparse = filled(k)%n /= product(dsize(1:naos))
                end if
            end if
            if (dd%kind(node) == DD_STRUCTURE .or. dd%kind(node) == DD_AOS) then
                call h5%placeholder(var%str(), status)
            else
                call write_values(k, dims)
            end if
            if (.not. status%ok()) return
            text = dd%documentation(node)
            call h5%attribute(var%str(), "documentation", text%str(), status)
            text = dd%units(node)
            if (text%length() > 0) call h5%attribute(var%str(), "units", text%str(), status)
            keep = [string_t ::]
            attr = dotted(dd%path(node))
            do i = 1, 2
                if (written%get(attr%str() // trim(merge("_error_upper", "_error_lower", i == 1))) > 0) &
                    keep = [keep, attr // trim(merge("_error_upper", "_error_lower", i == 1))]
            end do
            if (size(keep) > 0) then
                attr = join(keep, " ")
                call h5%attribute(var%str(), "ancillary_variables", attr%str(), status)
            end if
            if (dd%kind(node) /= DD_AOS) then
                coords = meta%coordinates(node, homogeneous)
                keep = [string_t ::]
                do i = 1, size(coords)
                    if (written%get(coords(i)%str()) > 0) keep = [keep, coords(i)]
                end do
                if (size(keep) > 0) then
                    attr = join(keep, " ")
                    call h5%attribute(var%str(), "coordinates", attr%str(), status)
                end if
            end if
            if (sparse) then
                if (ndim == 0) then
                    call h5%attribute(var%str(), "sparse", &
                        "Sparse data, missing data is filled with _FillValue (" // fill_text(node) // ")", status)
                else
                    call h5%attribute(var%str(), "sparse", "Sparse data, data shapes are stored in " &
                        // txt(dotted(dd%path(node))) // ":shape", status)
                    call grow_dim(string(ndim) // "D", int(ndim, int64))
                    call h5%write(var%str() // ":shape", int(shapes, int32), status, &
                        dims=[dsize(1:naos), int(ndim, int64)])
                    call h5%attribute(var%str() // ":shape", "documentation", "Shape information for " &
                        // txt(dotted(dd%path(node))) // ".", status)
                    call defer(var // ":shape", [dims(1:naos), string(ndim) // "D"])
                end if
            end if
            if (.not. status%ok()) return
        end do
        ! dimensions without a variable of their own, then the dimension lists
        do i = 1, size(dim_names)
            if (written%get(dim_names(i)%str()) > 0) then
                ! a 1-D variable over its own dimension is the coordinate variable
                node = dd%node(ids%name%str(), txt(dim_names(i)%replace(".", "/")))
                if (node > 0) then
                    dims = meta%dimensions(node, homogeneous)
                    if (size(dims) == 1) then
                        if (dims(1) == dim_names(i)) cycle
                    end if
                end if
            end if
            call h5%dimension(group%str() // "/" // dim_names(i)%str(), sizes(i), status)
            if (.not. status%ok()) return
        end do
        do k = 1, nfilled
            node = filled(k)%dd
            if (dd%kind(node) == DD_STRUCTURE .or. dd%kind(node) == DD_AOS) cycle
            dims = meta%dimensions(node, homogeneous)
            if (size(dims) == 0) cycle
            call attach(group // "/" // dataset_name(node, dims), dims)
            if (.not. status%ok()) return
        end do
        do k = 1, size(later_paths)
            call attach(later_paths(k), later_dims(k)%v)
            if (.not. status%ok()) return
        end do

    contains

        !> netCDF-4 stores a variable that shares its name with a dimension without being
        !> that dimension's coordinate variable under a prefixed name.
        function dataset_name(node, dims) result(h5name)
            integer, intent(in) :: node
            type(string_t), intent(in) :: dims(:)
            type(string_t) :: h5name

            h5name = dotted(dd%path(node))
            if (dim_size%get(h5name%str()) == 0) return
            if (size(dims) == 1) then
                if (dims(1) == h5name) return
            end if
            h5name = NON_COORD // h5name
        end function dataset_name

        recursive subroutine collect(n, index)
            type(ids_node_t), intent(in), target :: n
            integer, intent(in) :: index(:)
            integer :: i, j, before

            if (.not. allocated(n%fields)) return
            do i = 1, size(n%fields)
                associate (f => n%fields(i))
                    if (f%dd == 0) cycle
                    select case (dd%kind(f%dd))
                    case (DD_STRUCTURE)
                        before = nfilled
                        call collect(f, index)
                        if (nfilled > before) call record(f, index)
                    case (DD_AOS)
                        if (.not. allocated(f%items)) cycle
                        if (size(f%items) == 0) cycle
                        call record(f, index)
                        do j = 1, size(f%items)
                            call collect(f%items(j), [index, j - 1])
                        end do
                    case default
                        if (allocated(f%leaf)) call record(f, index)
                    end select
                end associate
            end do
        end subroutine collect

        subroutine record(n, index)
            type(ids_node_t), intent(in), target :: n
            integer, intent(in) :: index(:)
            integer :: s
            type(filled_t), allocatable :: grown(:)
            type(instance_t), allocatable :: more(:)

            s = slot%get(txt(string(n%dd)))
            if (s == 0) then
                if (nfilled == size(filled)) then
                    allocate (grown(2 * nfilled))
                    grown(1:nfilled) = filled(1:nfilled)
                    call move_alloc(grown, filled)
                end if
                nfilled = nfilled + 1
                s = nfilled
                filled(s)%dd = n%dd
                allocate (filled(s)%items(4))
                call slot%set(txt(string(n%dd)), s)
            end if
            if (filled(s)%n == size(filled(s)%items)) then
                allocate (more(2 * filled(s)%n))
                more(1:filled(s)%n) = filled(s)%items(1:filled(s)%n)
                call move_alloc(more, filled(s)%items)
            end if
            filled(s)%n = filled(s)%n + 1
            filled(s)%items(filled(s)%n)%index = index
            filled(s)%items(filled(s)%n)%node => n
        end subroutine record

        function node_shape(n, d) result(s)
            type(ids_node_t), intent(in) :: n
            integer, intent(in) :: d
            integer(int64), allocatable :: s(:)

            if (dd%kind(d) == DD_AOS) then
                s = [size(n%items, kind=int64)]
            else
                s = n%leaf%shape
            end if
        end function node_shape

        subroutine grow_dim(name, extent)
            type(string_t), intent(in) :: name
            integer(int64), intent(in) :: extent
            integer :: idx

            idx = dim_size%get(name%str())
            if (idx == 0) then
                dim_names = [dim_names, name]
                sizes = [sizes, extent]
                call dim_size%set(name%str(), size(sizes))
            else
                sizes(idx) = max(sizes(idx), extent)
            end if
        end subroutine grow_dim

        integer(int64) function dim_value(name)
            type(string_t), intent(in) :: name
            integer :: idx

            idx = dim_size%get(name%str())
            dim_value = 0
            if (idx > 0) dim_value = sizes(idx)
        end function dim_value

        function fill_text(d) result(t)
            integer, intent(in) :: d
            character(len=:), allocatable :: t
            type(string_t) :: s

            select case (dd%kind(d))
            case (DD_FLT)
                s = string(FILL_FLT)
            case (DD_INT)
                s = string(FILL_INT)
            case default
                s = ""
            end select
            t = s%str()
        end function fill_text

        subroutine defer(path, dims)
            type(string_t), intent(in) :: path
            type(string_t), intent(in) :: dims(:)

            later_paths = [later_paths, path]
            later_dims = [later_dims, names_t(dims)]
        end subroutine defer

        subroutine attach(path, dims)
            type(string_t), intent(in) :: path
            type(string_t), intent(in) :: dims(:)
            type(string_t), allocatable :: scales(:)
            integer :: i

            allocate (scales(size(dims)))
            do i = 1, size(dims)
                scales(i) = group // "/" // dims(i)
            end do
            call h5%attach_scales(path%str(), scales, status)
        end subroutine attach

        !> Tensorize filled node `k` into C order and write it.
        subroutine write_values(k, dims)
            integer, intent(in) :: k
            type(string_t), intent(in) :: dims(:)
            integer(int64), allocatable :: total(:)
            real(real64), allocatable :: r(:)
            integer(int32), allocatable :: iv(:)
            complex(real64), allocatable :: z(:)
            type(string_t), allocatable :: sv(:)
            integer(int64) :: ntotal, e, nleaf
            integer(int64), allocatable :: pos(:)
            integer :: d, j, kind

            d = filled(k)%dd
            kind = dd%kind(d)
            total = [(dim_value(dims(j)), j=1, size(dims))]
            ntotal = product(total)
            select case (kind)
            case (DD_FLT)
                allocate (r(ntotal))
                r = FILL_FLT
            case (DD_INT)
                allocate (iv(ntotal))
                iv = FILL_INT
            case (DD_CPX)
                allocate (z(ntotal))
                z = cmplx(FILL_FLT, FILL_FLT, real64)
            case (DD_STR)
                allocate (sv(ntotal))
                sv = ""
            end select
            do j = 1, filled(k)%n
                associate (leaf => filled(k)%items(j)%node%leaf)
                    nleaf = product(leaf%shape)
                    pos = positions(filled(k)%items(j)%index, leaf%shape, total)
                    do e = 1, nleaf
                        select case (kind)
                        case (DD_FLT)
                            r(pos(e)) = leaf%reals(e)
                        case (DD_INT)
                            iv(pos(e)) = leaf%ints(e)
                        case (DD_CPX)
                            z(pos(e)) = leaf%cplx(e)
                        case (DD_STR)
                            sv(pos(e)) = leaf%strs(e)
                        end select
                    end do
                end associate
            end do
            call h5%set_deflate(1, shuffle=.true.)
            select case (kind)
            case (DD_FLT)
                call h5%write(var%str(), r, status, dims=total)
                if (status%ok()) call h5%attribute(var%str(), "_FillValue", [FILL_FLT], status)
            case (DD_INT)
                call h5%write(var%str(), iv, status, dims=total)
                if (status%ok()) call h5%attribute(var%str(), "_FillValue", [FILL_INT], status)
            case (DD_CPX)
                if (.not. complex_done) then
                    call h5%commit_complex(COMPLEX_TYPE, status)
                    complex_done = .true.
                end if
                call h5%write(var%str(), z, status, dims=total, named_type=COMPLEX_TYPE)
            case (DD_STR)
                call h5%set_deflate(0)
                call h5%write(var%str(), sv, status, dims=total)
                if (status%ok()) call h5%attribute(var%str(), "_FillValue", [string("")], status)
            end select
            call h5%set_deflate(0)
        end subroutine write_values

    end subroutine write_ids

    !> C-order offset (from 0) of `index` in an array of extents `extent`.
    pure integer(int64) function c_offset(index, extent)
        integer, intent(in) :: index(:)
        integer(int64), intent(in) :: extent(:)
        integer :: i

        c_offset = 0
        do i = 1, size(index)
            c_offset = c_offset * extent(i) + index(i)
        end do
    end function c_offset

    !> Positions (from 1) in the C-order tensor of extents `total` of the elements of a
    !> leaf of DD-order `shape`, taken in Fortran order, at array-of-structure `index`.
    pure function positions(index, shape, total) result(pos)
        integer, intent(in) :: index(:)
        integer(int64), intent(in) :: shape(:), total(:)
        integer(int64), allocatable :: pos(:)
        integer(int64) :: base, e, rest, off
        integer(int64), allocatable :: stride(:)
        integer :: naos, r, d

        naos = size(index)
        r = size(shape)
        allocate (pos(product(shape)), stride(r))
        base = c_offset(index, total(1:naos)) * product(total(naos + 1:))
        do d = 1, r
            stride(d) = product(total(naos + d + 1:))
        end do
        do e = 0, size(pos, kind=int64) - 1
            rest = e
            off = 0
            do d = 1, r
                off = off + mod(rest, shape(d)) * stride(d)
                rest = rest / shape(d)
            end do
            pos(e + 1) = base + off + 1
        end do
    end function positions

    ! ================================================================== reading

    !> Read occurrence `occurrence` of IDS `ids%name` from the netCDF file open in `h5`.
    !> The file's Data Dictionary version must be the one of `ids`.
    subroutine read_ids(h5, ids, occurrence, status)
        type(h5_reader_t), intent(inout) :: h5
        type(ids_t), intent(inout), target :: ids
        integer, intent(in) :: occurrence
        type(fortio_status_t), intent(inout) :: status
        type(nc_meta_t) :: meta
        type(string_t) :: group, version, name, dimpath
        type(string_t), allocatable :: names(:), dims(:), sv(:), prefixes(:)
        integer(int64), allocatable :: fdims(:), shapes(:), leaf_shape(:), aos_ext(:), iv(:)
        real(real64), allocatable :: r(:)
        complex(real64), allocatable :: z(:)
        type(h5_type_t) :: t
        integer :: k, kk, node, ndim, naos, j, i
        integer, allocatable :: indices(:, :), nodes(:), perm(:)
        integer(int64), allocatable :: pos(:)
        type(dd_t), pointer :: dd
        logical :: homogeneous, sparse
        integer, allocatable :: chain(:)
        integer :: target_node

        dd => ids%dd
        group = "/" // ids%name // "/" // string(occurrence)
        call h5%read_attribute("/", "data_dictionary_version", version, status)
        if (.not. status%ok()) return
        if (version /= dd%version) then
            call status%set(FORTIO_ENOTSUP, "file has Data Dictionary " // version%str() // &
                ", the IDS " // dd%version%str())
            return
        end if
        call h5%children(group%str(), names, status)
        if (.not. status%ok()) return
        call meta%build(dd, ids%name%str())
        homogeneous = .false.
        allocate (nodes(size(names)))
        nodes = 0
        do k = 1, size(names)
            if (names(k) == "ids_properties.homogeneous_time") then
                call h5%read(group%str() // "/" // names(k)%str(), iv, status)
                if (status%ok() .and. size(iv) > 0) homogeneous = iv(1) == 1
            end if
            if (names(k)%ends_with(":shape")) cycle
            if (names(k)%starts_with(NON_COORD)) then
                dimpath = names(k)%slice(len_trim(NON_COORD) + 1, -1)
                nodes(k) = dd%node(ids%name%str(), txt(dimpath%replace(".", "/")))
            else
                name = group // "/" // names(k)
                if (dimension_only(name)) cycle
                nodes(k) = dd%node(ids%name%str(), txt(names(k)%replace(".", "/")))
            end if
        end do
        ! Data Dictionary order (node numbers) resizes every array of structures before
        ! the nodes below it
        perm = sort_index(nodes)
        do kk = 1, size(perm)
            k = perm(kk)
            node = nodes(k)
            if (node == 0) cycle
            name = group // "/" // names(k)
            if (dd%kind(node) == DD_STRUCTURE) cycle
            ndim = dd%rank(node)
            dims = meta%dimensions(node, homogeneous)
            naos = size(dims) - ndim
            sparse = h5%has_attribute(name%str(), "sparse")
            call aos_instances(node, prefixes, indices)
            if (dd%kind(node) == DD_AOS) then
                if (sparse) then
                    call h5%read(name%str() // ":shape", shapes, status)
                    if (.not. status%ok()) return
                    call h5%shape(name%str() // ":shape", fdims, status)
                else
                    dimpath = group // "/" // dims(size(dims))
                    call h5%shape(dimpath%str(), fdims, status)
                end if
                if (.not. status%ok()) return
                do j = 1, size(prefixes)
                    if (sparse) then
                        i = int(shapes(c_offset(indices(:, j), fdims(1:naos)) + 1))
                    else
                        i = int(fdims(1))
                    end if
                    call ids%resize(prefixes(j)%str() // dd%name(node)%str(), i, status)
                    if (.not. status%ok()) return
                end do
                cycle
            end if
            call h5%shape(name%str(), fdims, status)
            if (.not. status%ok()) return
            if (sparse .and. ndim > 0) then
                call h5%read(name%str() // ":shape", shapes, status)
                if (.not. status%ok()) return
            end if
            call h5%datatype(name%str(), t, status)
            select case (dd%kind(node))
            case (DD_FLT)
                call h5%read(name%str(), r, status)
            case (DD_INT)
                call h5%read(name%str(), iv, status)
            case (DD_CPX)
                call h5%read(name%str(), z, status)
            case (DD_STR)
                call h5%read(name%str(), sv, status)
            end select
            if (.not. status%ok()) return
            do j = 1, size(prefixes)
                if (ndim == 0) then
                    pos = [c_offset(indices(:, j), fdims(1:naos)) + 1]
                    leaf_shape = [integer(int64) ::]
                    if (sparse) then
                        if (is_fill(dd%kind(node), pos(1))) cycle
                    end if
                else
                    if (sparse) then
                        i = int(c_offset(indices(:, j), fdims(1:naos)))
                        leaf_shape = shapes(i * ndim + 1:i * ndim + ndim)
                        if (any(leaf_shape == 0)) cycle
                    else
                        leaf_shape = fdims(naos + 1:)
                    end if
                    pos = positions(indices(:, j), leaf_shape, fdims)
                end if
                select case (dd%kind(node))
                case (DD_FLT)
                    call ids%put_flat(path_of(j), leaf_shape, status, reals=r(pos))
                case (DD_INT)
                    call ids%put_flat(path_of(j), leaf_shape, status, ints=int(iv(pos), int32))
                case (DD_CPX)
                    call ids%put_flat(path_of(j), leaf_shape, status, cplx=z(pos))
                case (DD_STR)
                    call ids%put_flat(path_of(j), leaf_shape, status, strs=sv(pos))
                end select
                if (.not. status%ok()) return
            end do
        end do

    contains

        logical function dimension_only(path)
            type(string_t), intent(in) :: path
            type(string_t) :: label
            type(fortio_status_t) :: st

            dimension_only = .false.
            if (.not. h5%has_attribute(path%str(), "NAME")) return
            call h5%read_attribute(path%str(), "NAME", label, st)
            if (st%ok()) dimension_only = label%starts_with(DIM_ONLY)
        end function dimension_only

        function path_of(j) result(p)
            integer, intent(in) :: j
            character(len=:), allocatable :: p

            p = prefixes(j)%str() // dd%name(node)%str()
        end function path_of

        logical function is_fill(kind, at)
            integer, intent(in) :: kind
            integer(int64), intent(in) :: at

            select case (kind)
            case (DD_FLT)
                is_fill = r(at) == FILL_FLT
            case (DD_INT)
                is_fill = iv(at) == FILL_INT
            case (DD_STR)
                is_fill = len(sv(at)) == 0
            case default
                is_fill = .false.
            end select
        end function is_fill



        !> Path prefixes (ending in `/`) and indices (from 0) of all existing instances of
        !> the parent structure of `node`.
        subroutine aos_instances(node, prefixes, indices)
            integer, intent(in) :: node
            type(string_t), allocatable, intent(out) :: prefixes(:)
            integer, allocatable, intent(out) :: indices(:, :)
            integer :: p

            chain = [integer ::]
            p = dd%parent(node)
            do while (p > 0)
                if (dd%kind(p) == DD_AOS) chain = [p, chain]
                p = dd%parent(p)
            end do
            allocate (prefixes(0), indices(size(chain), 0))
            target_node = node
            call expand(1, string(""), [integer ::], dd%ids(node), prefixes, indices)
        end subroutine aos_instances

        recursive subroutine expand(level, prefix, index, from, prefixes, indices)
            integer, intent(in) :: level, from
            type(string_t), intent(in) :: prefix
            integer, intent(in) :: index(:)
            type(string_t), allocatable, intent(inout) :: prefixes(:)
            integer, allocatable, intent(inout) :: indices(:, :)
            type(string_t) :: base
            integer :: n, j

            if (level > size(chain)) then
                base = prefix // relative(from, dd%parent(target_node))
                prefixes = [prefixes, base]
                indices = reshape([indices, index], [size(chain), size(prefixes)])
                return
            end if
            base = prefix // relative(from, chain(level))
            base = base%slice(1, -2)
            n = ids%count(base%str())
            do j = 1, n
                call expand(level + 1, base // "(" // string(j) // ")/", [index, j - 1], &
                    chain(level), prefixes, indices)
            end do
        end subroutine expand

        !> Path from node `from` (exclusive) down to node `to` (inclusive), ending in `/`.
        function relative(from, to) result(p)
            integer, intent(in) :: from, to
            type(string_t) :: p
            integer :: q

            p = ""
            q = to
            do while (q /= from .and. q > 0)
                if (dd%kind(q) == DD_IDS) exit
                p = dd%name(q) // "/" // p
                q = dd%parent(q)
            end do
        end function relative

    end subroutine read_ids

    !> Permutation that orders `key` ascending (stable merge sort).
    pure function sort_index(key) result(perm)
        integer, intent(in) :: key(:)
        integer, allocatable :: perm(:)
        integer, allocatable :: tmp(:)
        integer :: n, width, lo, mid, hi, i, j, k

        n = size(key)
        perm = [(i, i=1, n)]
        allocate (tmp(n))
        width = 1
        do while (width < n)
            do lo = 1, n, 2 * width
                mid = min(lo + width, n + 1)
                hi = min(lo + 2 * width, n + 1)
                i = lo
                j = mid
                do k = lo, hi - 1
                    if (i < mid .and. (j >= hi .or. key(perm(min(i, n))) <= key(perm(min(j, n))))) then
                        tmp(k) = perm(i)
                        i = i + 1
                    else
                        tmp(k) = perm(j)
                        j = j + 1
                    end if
                end do
            end do
            perm = tmp
            width = 2 * width
        end do
    end function sort_index

    !> Filled nodes in Data Dictionary order.
    subroutine order_by_dd(filled)
        type(filled_t), intent(inout) :: filled(:)
        integer :: k

        filled = filled(sort_index([(filled(k)%dd, k=1, size(filled))]))
    end subroutine order_by_dd

end module fortimas_netcdf
