!> IDSs in the HDF5 layout of the IMAS Access Layer (IMAS-Core's HDF5 backend).
!>
!> A data entry is a directory with `master.h5`, which links every stored IDS, and one
!> file `<ids>.h5` (`<ids>_<occurrence>.h5` for occurrence > 0) per IDS. Both files
!> start after a 1024-byte user block and carry `HDF5_BACKEND_VERSION = "1.0"`. The
!> group `<ids>[_<occurrence>]` holds one dataset per filled node, named by its path
!> with `&` between the parts and `[]` after every array of structures:
!>
!> - `a[]&b`: the values of all elements, the array-of-structure dimensions first,
!>   then the data dimensions in reverse DD order, padded with the IMAS empty values
!> - `a[]&b_SHAPE`: int32 shape of every element's data (reverse DD order)
!> - `a[]&AOS_SHAPE`: int32 size of the array of structures in every element above it
!>
!> Complex values are the compound {real, imaginary}, strings variable-length UTF-8.
module fortimas_alh5
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio_status, only: fortio_status_t, FORTIO_ENOTFOUND, FORTIO_EFORMAT
    use fortio_string, only: string_t, string, join, assignment(=), operator(//), &
        operator(==), operator(/=)
    use fortio_h5read, only: h5_reader_t
    use fortio_h5write, only: h5_writer_t
    use fortimas_map, only: map_t
    use fortimas_dd, only: dd_t, DD_IDS, DD_STRUCTURE, DD_AOS, DD_STR, DD_INT, DD_FLT, DD_CPX
    use fortimas_ids, only: ids_t, ids_node_t, leaf_t
    implicit none
    private

    public :: write_al, write_al_ids, write_al_master, read_al

    real(real64), parameter :: EMPTY_FLT = -9.0e40_real64
    integer(int32), parameter :: EMPTY_INT = -999999999
    integer(int64), parameter :: USER_BLOCK = 1024
    character(len=*), parameter :: BACKEND_VERSION = "1.0"

    type :: instance_t
        integer, allocatable :: index(:)
        type(ids_node_t), pointer :: node => null()
    end type instance_t

    type :: filled_t
        integer :: dd = 0
        integer :: n = 0
        type(instance_t), allocatable :: items(:)
    end type filled_t

contains

    function txt(s) result(c)
        type(string_t), intent(in) :: s
        character(len=:), allocatable :: c

        c = s%str()
    end function txt

    function entry_name(ids, occurrence) result(n)
        character(len=*), intent(in) :: ids
        integer, intent(in) :: occurrence
        character(len=:), allocatable :: n
        type(string_t) :: s

        n = ids
        if (occurrence > 0) then
            s = string(occurrence)
            n = ids // "_" // s%str()
        end if
    end function entry_name

    !> Tensorized dataset name of DD node `node`: `a[]&b&c` for path a/b/c, a an AoS.
    function tensor_name(dd, node) result(t)
        type(dd_t), intent(in) :: dd
        integer, intent(in) :: node
        character(len=:), allocatable :: t
        integer :: p

        t = ""
        p = node
        do while (p > 0)
            if (dd%kind(p) == DD_IDS) exit
            if (len(t) > 0) t = "&" // t
            if (dd%kind(p) == DD_AOS) then
                t = txt(dd%name(p)) // "[]" // t
            else
                t = txt(dd%name(p)) // t
            end if
            p = dd%parent(p)
        end do
    end function tensor_name

    !> Arrays of structures enclosing DD node `node`, outermost first (not `node`).
    function enclosing(dd, node) result(chain)
        type(dd_t), intent(in) :: dd
        integer, intent(in) :: node
        integer, allocatable :: chain(:)
        integer :: p

        allocate (chain(0))
        p = dd%parent(node)
        do while (p > 0)
            if (dd%kind(p) == DD_AOS) chain = [p, chain]
            p = dd%parent(p)
        end do
    end function enclosing

    !> C-order offset (from 0) of `index` in extents `extent`.
    pure integer(int64) function c_offset(index, extent)
        integer, intent(in) :: index(:)
        integer(int64), intent(in) :: extent(:)
        integer :: i

        c_offset = 0
        do i = 1, size(index)
            c_offset = c_offset * extent(i) + index(i)
        end do
    end function c_offset

    ! ================================================================== writing

    !> Write the IDSs `list` with their `occurrences` as the data entry in `dir`, which
    !> must exist. `master.h5` links exactly these IDSs.
    subroutine write_al(dir, list, occurrences, status)
        character(len=*), intent(in) :: dir
        type(ids_t), intent(inout), target :: list(:)
        integer, intent(in) :: occurrences(:)
        type(fortio_status_t), intent(inout) :: status
        type(string_t), allocatable :: names(:)
        integer :: k

        allocate (names(size(list)))
        do k = 1, size(list)
            call write_al_ids(dir, list(k), occurrences(k), status)
            if (.not. status%ok()) return
            names(k) = list(k)%name
        end do
        call write_al_master(dir, names, occurrences, status)
    end subroutine write_al

    !> `master.h5` of the data entry in `dir`, linking IDS `names(k)` occurrence
    !> `occurrences(k)`.
    subroutine write_al_master(dir, names, occurrences, status)
        character(len=*), intent(in) :: dir
        type(string_t), intent(in) :: names(:)
        integer, intent(in) :: occurrences(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_writer_t) :: master
        character(len=:), allocatable :: name
        integer :: k

        call master%create(dir // "/master.h5", status, userblock=USER_BLOCK)
        if (.not. status%ok()) return
        call master%attribute("/", "HDF5_BACKEND_VERSION", BACKEND_VERSION, status)
        do k = 1, size(names)
            name = entry_name(names(k)%str(), occurrences(k))
            call master%external_link("/" // name, "./" // name // ".h5", name, status)
            if (.not. status%ok()) return
        end do
        call master%close(status)
    end subroutine write_al_master

    !> The file of one IDS in the data entry `dir` (`master.h5` is not touched).
    subroutine write_al_ids(dir, ids, occurrence, status)
        character(len=*), intent(in) :: dir
        type(ids_t), intent(inout), target :: ids
        integer, intent(in) :: occurrence
        type(fortio_status_t), intent(inout) :: status

        call write_ids_file(dir, ids, occurrence, status)
    end subroutine write_al_ids

    subroutine write_ids_file(dir, ids, occurrence, status)
        character(len=*), intent(in) :: dir
        type(ids_t), intent(inout), target :: ids
        integer, intent(in) :: occurrence
        type(fortio_status_t), intent(inout) :: status
        type(h5_writer_t) :: h5
        type(dd_t), pointer :: dd
        type(filled_t), allocatable :: filled(:)
        type(map_t) :: slot
        integer(int64), allocatable :: aos_max(:)
        integer :: nfilled, k
        character(len=:), allocatable :: group

        dd => ids%dd
        call ids%put("ids_properties/version_put/data_dictionary", dd%version%str(), status)
        call ids%put("ids_properties/version_put/access_layer", "N/A", status)
        call ids%put("ids_properties/version_put/access_layer_language", "fortimas 0.1.0", status)
        call status%clear()
        group = "/" // entry_name(ids%name%str(), occurrence)
        call h5%create(dir // "/" // entry_name(ids%name%str(), occurrence) // ".h5", status, &
            userblock=USER_BLOCK)
        if (.not. status%ok()) return
        call h5%attribute("/", "HDF5_BACKEND_VERSION", BACKEND_VERSION, status)
        call h5%create_group(group, status)
        if (.not. status%ok()) return
        allocate (filled(64), aos_max(dd%count))
        aos_max = 0
        nfilled = 0
        call collect(ids%root, [integer ::])
        call h5%set_deflate(1)
        ! unlimited dimensions as IMAS-Core writes them, so that its put_slice can append
        call h5%set_extendible(.true.)
        do k = 1, nfilled
            if (dd%kind(filled(k)%dd) == DD_AOS) then
                call write_aos_shape(filled(k))
            else
                call write_leaf(filled(k))
            end if
            if (.not. status%ok()) exit
        end do
        call h5%close(status)

    contains

        recursive subroutine collect(n, index)
            type(ids_node_t), intent(in), target :: n
            integer, intent(in) :: index(:)
            integer :: i, j

            if (.not. allocated(n%fields)) return
            do i = 1, size(n%fields)
                associate (f => n%fields(i))
                    if (f%dd == 0) cycle
                    select case (dd%kind(f%dd))
                    case (DD_STRUCTURE)
                        call collect(f, index)
                    case (DD_AOS)
                        if (.not. allocated(f%items)) cycle
                        if (size(f%items) == 0) cycle
                        call record(f, index)
                        aos_max(f%dd) = max(aos_max(f%dd), size(f%items, kind=int64))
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
            type(string_t) :: key

            key = string(n%dd)
            s = slot%get(key%str())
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
                call slot%set(key%str(), s)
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

        !> Extents of the enclosing arrays of structures of `node`.
        function aos_extent(node) result(e)
            integer, intent(in) :: node
            integer(int64), allocatable :: e(:)
            integer, allocatable :: chain(:)
            integer :: i

            chain = enclosing(dd, node)
            allocate (e(size(chain)))
            do i = 1, size(chain)
                e(i) = aos_max(chain(i))
            end do
        end function aos_extent

        subroutine write_aos_shape(f)
            type(filled_t), intent(in) :: f
            integer(int64), allocatable :: ext(:)
            integer(int32), allocatable :: counts(:)
            integer :: j

            ext = aos_extent(f%dd)
            allocate (counts(max(1_int64, product(ext))))
            counts = 0
            do j = 1, f%n
                counts(c_offset(f%items(j)%index, ext) + 1) = size(f%items(j)%node%items)
            end do
            call h5%write(group // "/" // tensor_name(dd, f%dd) // "&AOS_SHAPE", counts, status, &
                dims=[ext, 1_int64])
        end subroutine write_aos_shape

        subroutine write_leaf(f)
            type(filled_t), intent(in) :: f
            integer(int64), allocatable :: ext(:), dmax(:), dims(:), s(:)
            integer(int64) :: block, base, e, nleaf
            integer(int64), allocatable :: pos(:)
            integer(int32), allocatable :: shapes(:)
            real(real64), allocatable :: r(:)
            integer(int32), allocatable :: iv(:)
            complex(real64), allocatable :: z(:)
            type(string_t), allocatable :: sv(:)
            integer :: j, rank, kind, d
            character(len=:), allocatable :: path

            kind = dd%kind(f%dd)
            rank = dd%rank(f%dd)
            ext = aos_extent(f%dd)
            allocate (dmax(rank))
            dmax = 0
            do j = 1, f%n
                s = f%items(j)%node%leaf%shape
                do d = 1, rank
                    dmax(d) = max(dmax(d), s(d))
                end do
            end do
            block = product(dmax)
            dims = [ext, dmax(rank:1:-1)]
            nleaf = product(ext) * block
            select case (kind)
            case (DD_FLT)
                allocate (r(nleaf))
                r = EMPTY_FLT
            case (DD_INT)
                allocate (iv(nleaf))
                iv = EMPTY_INT
            case (DD_CPX)
                allocate (z(nleaf))
                z = cmplx(EMPTY_FLT, EMPTY_FLT, real64)
            case (DD_STR)
                allocate (sv(nleaf))
                sv = ""
            end select
            if (rank > 0 .and. size(ext) > 0) then
                allocate (shapes(product(ext) * rank))
                shapes = 0
            end if
            do j = 1, f%n
                associate (leaf => f%items(j)%node%leaf)
                    base = c_offset(f%items(j)%index, ext) * block
                    pos = base + positions(leaf%shape, dmax)
                    select case (kind)
                    case (DD_FLT)
                        r(pos) = leaf%reals
                    case (DD_INT)
                        iv(pos) = leaf%ints
                    case (DD_CPX)
                        z(pos) = leaf%cplx
                    case (DD_STR)
                        do e = 1, size(pos)
                            sv(pos(e)) = leaf%strs(e)
                        end do
                    end select
                    if (allocated(shapes)) then
                        e = c_offset(f%items(j)%index, ext) * rank
                        shapes(e + 1:e + rank) = int(leaf%shape(rank:1:-1), int32)
                    end if
                end associate
            end do
            path = group // "/" // tensor_name(dd, f%dd)
            if (size(dims) == 0) then
                ! scalars are contiguous, as IMAS-Core stores them
                call h5%set_deflate(0)
            end if
            select case (kind)
            case (DD_FLT)
                call h5%write(path, r, status, dims=dims)
            case (DD_INT)
                call h5%write(path, iv, status, dims=dims)
            case (DD_CPX)
                call h5%write(path, z, status, dims=dims, members=[character(len=9) :: "real", "imaginary"])
            case (DD_STR)
                call h5%set_deflate(0)
                call h5%set_extendible(.false.)
                call h5%write(path, sv, status, dims=dims)
                call h5%set_extendible(.true.)
            end select
            call h5%set_deflate(1)
            if (.not. status%ok()) return
            if (allocated(shapes)) call h5%write(path // "_SHAPE", shapes, status, dims=[ext, int(rank, int64)])
        end subroutine write_leaf

    end subroutine write_ids_file

    !> Offsets (from 1) of the elements of an array of DD shape `shape`, in Fortran
    !> order, in a block of DD extents `extent` stored in Fortran order.
    pure function positions(shape, extent) result(pos)
        integer(int64), intent(in) :: shape(:), extent(:)
        integer(int64), allocatable :: pos(:)
        integer(int64) :: k, n, rest, off, stride
        integer :: d

        n = product(shape)
        allocate (pos(n))
        do k = 0, n - 1
            rest = k
            off = 0
            stride = 1
            do d = 1, size(shape)
                off = off + mod(rest, shape(d)) * stride
                rest = rest / shape(d)
                stride = stride * extent(d)
            end do
            pos(k + 1) = off + 1
        end do
    end function positions

    ! ================================================================== reading

    !> Read occurrence `occurrence` of IDS `ids%name` from the data entry in `dir`.
    subroutine read_al(dir, ids, occurrence, status)
        character(len=*), intent(in) :: dir
        type(ids_t), intent(inout), target :: ids
        integer, intent(in) :: occurrence
        type(fortio_status_t), intent(inout) :: status
        type(h5_reader_t) :: h5
        type(fortio_status_t) :: closing
        type(dd_t), pointer :: dd
        type(string_t), allocatable :: names(:)
        integer, allocatable :: nodes(:), order(:), depth(:)
        logical, allocatable :: is_aos(:)
        character(len=:), allocatable :: group, name
        integer :: k, j
        ! state of `instances` and `expand`
        integer, allocatable :: chain(:), found_index(:, :)
        type(string_t), allocatable :: found(:)
        integer :: target_node

        dd => ids%dd
        name = entry_name(ids%name%str(), occurrence)
        group = "/" // name
        call h5%open(dir // "/" // name // ".h5", status)
        if (.not. status%ok()) return
        call h5%children(group, names, status)
        if (.not. status%ok()) then
            call h5%close(closing)
            return
        end if
        allocate (nodes(size(names)), depth(size(names)), is_aos(size(names)))
        nodes = 0
        depth = 0
        is_aos = .false.
        do k = 1, size(names)
            if (names(k)%ends_with("&AOS_SHAPE")) then
                is_aos(k) = .true.
                nodes(k) = node_of(txt(names(k)%slice(1, -11)))
            else if (names(k)%ends_with("_SHAPE")) then
                cycle
            else
                nodes(k) = node_of(txt(names(k)))
            end if
            if (nodes(k) > 0) depth(k) = size(enclosing(dd, nodes(k)))
        end do
        ! arrays of structures before leaves, outer before inner
        order = sort_index(merge(depth, depth + 1000, is_aos))
        do j = 1, size(order)
            k = order(j)
            if (nodes(k) == 0) cycle
            if (is_aos(k)) then
                call read_aos_shape(k)
            else
                call read_leaf(k)
            end if
            if (.not. status%ok()) exit
        end do
        call h5%close(closing)

    contains

        !> DD node of a tensorized name (`a[]&b` is a/b), 0 if unknown.
        integer function node_of(t)
            character(len=*), intent(in) :: t
            character(len=:), allocatable :: p
            integer :: i

            p = ""
            i = 1
            do while (i <= len(t))
                if (t(i:i) == "&") then
                    p = p // "/"
                else if (t(i:i) /= "[" .and. t(i:i) /= "]") then
                    p = p // t(i:i)
                end if
                i = i + 1
            end do
            node_of = dd%node(ids%name%str(), p)
        end function node_of

        !> Indexed paths (prefix up to the parent of `node`, ending in `/`) and their
        !> 0-based indices for all existing elements of the enclosing arrays.
        subroutine instances(node, prefixes, indices)
            integer, intent(in) :: node
            type(string_t), allocatable, intent(out) :: prefixes(:)
            integer, allocatable, intent(out) :: indices(:, :)

            chain = enclosing(dd, node)
            target_node = node
            allocate (found(0), found_index(size(chain), 0))
            call expand(1, "", [integer ::], 0)
            call move_alloc(found, prefixes)
            call move_alloc(found_index, indices)
        end subroutine instances

        recursive subroutine expand(level, prefix, index, from)
            integer, intent(in) :: level, from
            character(len=*), intent(in) :: prefix
            integer, intent(in) :: index(:)
            character(len=:), allocatable :: base
            integer :: n, j
            type(string_t) :: s

            if (level > size(chain)) then
                found = [found, string_t_of(prefix // relative(from, dd%parent(target_node)))]
                found_index = reshape([found_index, index], [size(chain), size(found)])
                return
            end if
            base = prefix // relative(from, chain(level))
            base = base(1:len(base) - 1)
            n = ids%count(base)
            do j = 1, n
                s = string(j)
                call expand(level + 1, base // "(" // s%str() // ")/", [index, j - 1], chain(level))
            end do
        end subroutine expand

        !> Path from node `from` (exclusive) down to `to` (inclusive), ending in `/`.
        function relative(from, to) result(p)
            integer, intent(in) :: from, to
            character(len=:), allocatable :: p
            integer :: q

            p = ""
            q = to
            do while (q /= from .and. q > 0)
                if (dd%kind(q) == DD_IDS) exit
                p = txt(dd%name(q)) // "/" // p
                q = dd%parent(q)
            end do
        end function relative

        subroutine read_aos_shape(k)
            integer, intent(in) :: k
            integer(int64), allocatable :: counts(:), fdims(:)
            type(string_t), allocatable :: prefixes(:)
            integer, allocatable :: indices(:, :)
            integer :: j

            call h5%read(group // "/" // txt(names(k)), counts, status)
            if (.not. status%ok()) return
            call h5%shape(group // "/" // txt(names(k)), fdims, status)
            if (.not. status%ok()) return
            call instances(nodes(k), prefixes, indices)
            do j = 1, size(prefixes)
                call ids%resize(txt(prefixes(j)) // txt(dd%name(nodes(k))), &
                    int(counts(c_offset(indices(:, j), fdims(1:size(fdims) - 1)) + 1)), status)
                if (.not. status%ok()) return
            end do
        end subroutine read_aos_shape

        subroutine read_leaf(k)
            integer, intent(in) :: k
            integer(int64), allocatable :: fdims(:), sdims(:), shapes(:), ext(:), dmax(:), leaf_shape(:)
            integer(int64), allocatable :: iv(:), pos(:)
            integer(int64) :: block, base
            real(real64), allocatable :: r(:)
            complex(real64), allocatable :: z(:)
            type(string_t), allocatable :: sv(:), prefixes(:)
            integer, allocatable :: indices(:, :)
            integer :: j, rank, kind, naos
            character(len=:), allocatable :: path
            logical :: have_shapes

            kind = dd%kind(nodes(k))
            rank = dd%rank(nodes(k))
            path = group // "/" // txt(names(k))
            call h5%shape(path, fdims, status)
            if (.not. status%ok()) return
            naos = size(fdims) - rank
            if (naos < 0) then
                call status%set(FORTIO_EFORMAT, path // ": rank differs from the Data Dictionary")
                return
            end if
            ext = fdims(1:naos)
            dmax = fdims(size(fdims):naos + 1:-1)
            block = product(dmax)
            select case (kind)
            case (DD_FLT)
                call h5%read(path, r, status)
            case (DD_INT)
                call h5%read(path, iv, status)
            case (DD_CPX)
                call h5%read(path, z, status)
            case (DD_STR)
                call h5%read(path, sv, status)
            end select
            if (.not. status%ok()) return
            have_shapes = h5%exists(path // "_SHAPE")
            if (have_shapes) then
                call h5%read(path // "_SHAPE", shapes, status)
                if (.not. status%ok()) return
                call h5%shape(path // "_SHAPE", sdims, status)
            end if
            call instances(nodes(k), prefixes, indices)
            do j = 1, size(prefixes)
                if (have_shapes) then
                    base = c_offset(indices(:, j), ext) * rank
                    leaf_shape = shapes(base + rank:base + 1:-1)
                    if (any(leaf_shape == 0)) cycle
                else
                    leaf_shape = dmax
                end if
                base = c_offset(indices(:, j), ext) * block
                pos = base + positions(leaf_shape, dmax)
                if (rank == 0) then
                    ! an unset scalar in an array of structures holds the empty value
                    select case (kind)
                    case (DD_FLT)
                        if (r(pos(1)) == EMPTY_FLT) cycle
                    case (DD_INT)
                        if (iv(pos(1)) == EMPTY_INT) cycle
                    case (DD_CPX)
                        if (real(z(pos(1)), real64) == EMPTY_FLT .and. aimag(z(pos(1))) == EMPTY_FLT) cycle
                    case default
                        if (sv(pos(1))%length() == 0) cycle
                    end select
                end if
                select case (kind)
                case (DD_FLT)
                    call ids%put_flat(txt(prefixes(j)) // txt(dd%name(nodes(k))), leaf_shape, status, reals=r(pos))
                case (DD_INT)
                    call ids%put_flat(txt(prefixes(j)) // txt(dd%name(nodes(k))), leaf_shape, status, &
                        ints=int(iv(pos), int32))
                case (DD_CPX)
                    call ids%put_flat(txt(prefixes(j)) // txt(dd%name(nodes(k))), leaf_shape, status, cplx=z(pos))
                case (DD_STR)
                    call ids%put_flat(txt(prefixes(j)) // txt(dd%name(nodes(k))), leaf_shape, status, strs=sv(pos))
                end select
                if (.not. status%ok()) return
            end do


        end subroutine read_leaf

    end subroutine read_al

    function string_t_of(c) result(s)
        character(len=*), intent(in) :: c
        type(string_t) :: s

        s = c
    end function string_t_of

    !> Permutation that orders `key` ascending (stable).
    pure function sort_index(key) result(perm)
        integer, intent(in) :: key(:)
        integer, allocatable :: perm(:)
        integer :: i, j, t

        perm = [(i, i=1, size(key))]
        do i = 2, size(key)
            t = perm(i)
            j = i - 1
            do while (j >= 1)
                if (key(perm(j)) <= key(t)) exit
                perm(j + 1) = perm(j)
                j = j - 1
            end do
            perm(j + 1) = t
        end do
    end function sort_index

end module fortimas_alh5
