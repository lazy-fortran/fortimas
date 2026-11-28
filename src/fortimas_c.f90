!> C bindings of fortimas; the API is documented in include/fortimas.h.
module fortimas_c
    use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_int32_t, c_int64_t, c_double, &
        c_char, c_size_t, c_null_ptr, c_null_char, c_loc, c_f_pointer, c_associated
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio_status, only: fortio_status_t, FORTIO_ENOTFOUND, FORTIO_ESTATE, FORTIO_ERANGE, &
        FORTIO_ETYPE, FORTIO_ESHAPE
    use fortio_string, only: string_t, string, assignment(=), len
    use fortio_h5read, only: h5_reader_t
    use fortio_h5write, only: h5_writer_t
    use fortimas_dd, only: dd_t
    use fortimas_ids, only: ids_t, ids_node_t
    use fortimas_netcdf, only: write_ids, read_ids
    use fortimas_convert, only: convert_ids
    use fortimas_alh5, only: write_al_ids, write_al_master, read_al
    implicit none
    private

    ! the C entry points must be public to be exported from the shared library
    public :: fortimas_api_version, fortimas_last_error, fortimas_dd_load, fortimas_dd_extend, &
        fortimas_dd_free, fortimas_dd_version, fortimas_node, fortimas_node_units, &
        fortimas_ids_new, fortimas_ids_free, fortimas_ids_has, fortimas_ids_count, &
        fortimas_ids_resize, fortimas_ids_shape, fortimas_ids_put_double, &
        fortimas_ids_put_int, fortimas_ids_put_complex, fortimas_ids_put_string, &
        fortimas_ids_put_strings, fortimas_ids_get_double, fortimas_ids_get_int, &
        fortimas_ids_get_complex, fortimas_ids_get_string, fortimas_ids_get_strings, &
        fortimas_ids_filled_count, fortimas_ids_filled_path, fortimas_netcdf_write, &
        fortimas_netcdf_read, fortimas_ids_convert, fortimas_al_write, fortimas_al_read

    integer(c_int), parameter :: API_VERSION = 1

    type :: dd_box_t
        type(dd_t) :: dd
    end type dd_box_t

    type :: ids_box_t
        type(ids_t) :: ids
        type(string_t), allocatable :: filled(:)
    end type ids_box_t

    character(len=:), allocatable, save :: last_error

    interface
        pure function c_strlen(s) bind(C, name="strlen") result(n)
            import :: c_ptr, c_size_t
            type(c_ptr), value, intent(in) :: s
            integer(c_size_t) :: n
        end function c_strlen
    end interface

contains

    function from_c(p) result(text)
        type(c_ptr), intent(in) :: p
        character(len=:), allocatable :: text
        character(kind=c_char), pointer :: chars(:)
        integer :: n, i

        if (.not. c_associated(p)) then
            text = ""
            return
        end if
        n = int(c_strlen(p))
        call c_f_pointer(p, chars, [n])
        allocate (character(len=n) :: text)
        do i = 1, n
            text(i:i) = chars(i)
        end do
    end function from_c

    !> Copy `text` NUL-terminated into the C buffer `buffer` of `capacity` bytes.
    integer(c_int) function to_c(text, buffer, capacity) result(code)
        character(len=*), intent(in) :: text
        type(c_ptr), value :: buffer
        integer(c_size_t), value :: capacity
        character(kind=c_char), pointer :: chars(:)
        integer :: i

        code = 0
        if (.not. c_associated(buffer) .or. capacity == 0) then
            code = fail(FORTIO_ERANGE, "no output buffer")
            return
        end if
        call c_f_pointer(buffer, chars, [capacity])
        if (len(text) + 1 > capacity) then
            chars(1) = c_null_char
            code = fail(FORTIO_ERANGE, "output buffer too small")
            return
        end if
        do i = 1, len(text)
            chars(i) = text(i:i)
        end do
        chars(len(text) + 1) = c_null_char
    end function to_c

    integer(c_int) function fail(code, message)
        integer, intent(in) :: code
        character(len=*), intent(in) :: message

        last_error = message
        fail = int(code, c_int)
    end function fail

    integer(c_int) function result_of(status)
        type(fortio_status_t), intent(in) :: status

        if (status%ok()) then
            result_of = 0
        else
            result_of = fail(status%code, status%message)
        end if
    end function result_of

    function dd_of(handle) result(p)
        type(c_ptr), intent(in) :: handle
        type(dd_box_t), pointer :: p

        call c_f_pointer(handle, p)
    end function dd_of

    function ids_of(handle) result(p)
        type(c_ptr), intent(in) :: handle
        type(ids_box_t), pointer :: p

        call c_f_pointer(handle, p)
        if (allocated(p%filled)) deallocate (p%filled)
    end function ids_of

    !> Position (from 1) in a C-order array of DD-order `shape` of each element in
    !> Fortran order.
    function c_order(shape) result(perm)
        integer(int64), intent(in) :: shape(:)
        integer(int64), allocatable :: perm(:)
        integer(int64) :: k, rest, off
        integer :: d

        allocate (perm(product(shape)))
        do k = 0, size(perm, kind=int64) - 1
            rest = k
            off = 0
            do d = 1, size(shape)
                off = off + mod(rest, shape(d)) * product(shape(d + 1:))
                rest = rest / shape(d)
            end do
            perm(k + 1) = off + 1
        end do
    end function c_order

    ! ------------------------------------------------------------------ general

    integer(c_int) function fortimas_api_version() bind(C, name="fortimas_api_version")
        fortimas_api_version = API_VERSION
    end function fortimas_api_version

    integer(c_int) function fortimas_last_error(buffer, capacity) bind(C, name="fortimas_last_error")
        type(c_ptr), value :: buffer
        integer(c_size_t), value :: capacity

        if (.not. allocated(last_error)) last_error = ""
        fortimas_last_error = to_c(last_error, buffer, capacity)
    end function fortimas_last_error

    ! ------------------------------------------------------------------ Data Dictionary

    integer(c_int) function fortimas_dd_load(path, dd) bind(C, name="fortimas_dd_load")
        type(c_ptr), value :: path
        type(c_ptr), intent(out) :: dd
        type(dd_box_t), pointer :: box
        type(fortio_status_t) :: st

        dd = c_null_ptr
        allocate (box)
        call box%dd%load(from_c(path), st)
        fortimas_dd_load = result_of(st)
        if (fortimas_dd_load /= 0) then
            deallocate (box)
            return
        end if
        dd = c_loc(box)
    end function fortimas_dd_load

    integer(c_int) function fortimas_dd_extend(dd, path) bind(C, name="fortimas_dd_extend")
        type(c_ptr), value :: dd, path
        type(dd_box_t), pointer :: box
        type(fortio_status_t) :: st

        box => dd_of(dd)
        call box%dd%extend(from_c(path), st)
        fortimas_dd_extend = result_of(st)
    end function fortimas_dd_extend

    subroutine fortimas_dd_free(dd) bind(C, name="fortimas_dd_free")
        type(c_ptr), value :: dd
        type(dd_box_t), pointer :: box

        if (.not. c_associated(dd)) return
        box => dd_of(dd)
        deallocate (box)
    end subroutine fortimas_dd_free

    integer(c_int) function fortimas_dd_version(dd, buffer, capacity) bind(C, name="fortimas_dd_version")
        type(c_ptr), value :: dd, buffer
        integer(c_size_t), value :: capacity
        type(dd_box_t), pointer :: box

        box => dd_of(dd)
        fortimas_dd_version = to_c(box%dd%version%str(), buffer, capacity)
    end function fortimas_dd_version

    integer(c_int) function fortimas_node(dd, ids, path, kind, rank) bind(C, name="fortimas_node")
        type(c_ptr), value :: dd, ids, path
        integer(c_int), intent(out) :: kind, rank
        type(dd_box_t), pointer :: box
        integer :: i

        box => dd_of(dd)
        kind = -1
        rank = 0
        i = box%dd%node(from_c(ids), from_c(path))
        if (i == 0) then
            fortimas_node = fail(FORTIO_ENOTFOUND, from_c(ids) // "/" // from_c(path) // " not found")
            return
        end if
        kind = int(box%dd%kind(i), c_int)
        rank = int(box%dd%rank(i), c_int)
        fortimas_node = 0
    end function fortimas_node

    integer(c_int) function fortimas_node_units(dd, ids, path, buffer, capacity) &
            bind(C, name="fortimas_node_units")
        type(c_ptr), value :: dd, ids, path, buffer
        integer(c_size_t), value :: capacity
        type(dd_box_t), pointer :: box
        integer :: i
        type(string_t) :: units

        box => dd_of(dd)
        i = box%dd%node(from_c(ids), from_c(path))
        if (i == 0) then
            fortimas_node_units = fail(FORTIO_ENOTFOUND, from_c(ids) // "/" // from_c(path) // " not found")
            return
        end if
        units = box%dd%units(i)
        fortimas_node_units = to_c(units%str(), buffer, capacity)
    end function fortimas_node_units

    ! ------------------------------------------------------------------ IDSs

    integer(c_int) function fortimas_ids_new(dd, name, ids) bind(C, name="fortimas_ids_new")
        type(c_ptr), value :: dd, name
        type(c_ptr), intent(out) :: ids
        type(dd_box_t), pointer :: dbox
        type(ids_box_t), pointer :: box
        type(fortio_status_t) :: st

        ids = c_null_ptr
        dbox => dd_of(dd)
        allocate (box)
        call box%ids%init(dbox%dd, from_c(name), st)
        fortimas_ids_new = result_of(st)
        if (fortimas_ids_new /= 0) then
            deallocate (box)
            return
        end if
        ids = c_loc(box)
    end function fortimas_ids_new

    subroutine fortimas_ids_free(ids) bind(C, name="fortimas_ids_free")
        type(c_ptr), value :: ids
        type(ids_box_t), pointer :: box

        if (.not. c_associated(ids)) return
        call c_f_pointer(ids, box)
        deallocate (box)
    end subroutine fortimas_ids_free

    integer(c_int) function fortimas_ids_has(ids, path, has) bind(C, name="fortimas_ids_has")
        type(c_ptr), value :: ids, path
        integer(c_int), intent(out) :: has
        type(ids_box_t), pointer :: box

        call c_f_pointer(ids, box)
        has = merge(1_c_int, 0_c_int, box%ids%has(from_c(path)))
        fortimas_ids_has = 0
    end function fortimas_ids_has

    integer(c_int) function fortimas_ids_count(ids, path, count) bind(C, name="fortimas_ids_count")
        type(c_ptr), value :: ids, path
        integer(c_int), intent(out) :: count
        type(ids_box_t), pointer :: box

        call c_f_pointer(ids, box)
        count = int(box%ids%count(from_c(path)), c_int)
        fortimas_ids_count = 0
    end function fortimas_ids_count

    integer(c_int) function fortimas_ids_resize(ids, path, count) bind(C, name="fortimas_ids_resize")
        type(c_ptr), value :: ids, path
        integer(c_int), value :: count
        type(ids_box_t), pointer :: box
        type(fortio_status_t) :: st

        box => ids_of(ids)
        call box%ids%resize(from_c(path), int(count), st)
        fortimas_ids_resize = result_of(st)
    end function fortimas_ids_resize

    integer(c_int) function fortimas_ids_shape(ids, path, rank, shape) bind(C, name="fortimas_ids_shape")
        type(c_ptr), value :: ids, path
        integer(c_int), intent(out) :: rank
        integer(c_int64_t), intent(out) :: shape(6)
        type(ids_box_t), pointer :: box
        integer(int64), allocatable :: s(:)

        call c_f_pointer(ids, box)
        shape = 0
        rank = 0
        if (.not. associated(box%ids%leaf(from_c(path)))) then
            fortimas_ids_shape = fail(FORTIO_ENOTFOUND, from_c(path) // " is empty")
            return
        end if
        s = box%ids%shape(from_c(path))
        rank = int(size(s), c_int)
        shape(1:size(s)) = s
        fortimas_ids_shape = 0
    end function fortimas_ids_shape

    function shape_of(rank, shape) result(s)
        integer(c_int), intent(in) :: rank
        type(c_ptr), intent(in) :: shape
        integer(int64), allocatable :: s(:)
        integer(c_int64_t), pointer :: p(:)

        allocate (s(0))
        if (rank <= 0) return
        call c_f_pointer(shape, p, [rank])
        s = p
    end function shape_of

    integer(c_int) function fortimas_ids_put_double(ids, path, rank, shape, data) &
            bind(C, name="fortimas_ids_put_double")
        type(c_ptr), value :: ids, path, shape, data
        integer(c_int), value :: rank
        type(ids_box_t), pointer :: box
        real(c_double), pointer :: x(:)
        integer(int64), allocatable :: s(:)
        type(fortio_status_t) :: st

        box => ids_of(ids)
        s = shape_of(rank, shape)
        call c_f_pointer(data, x, [product(s)])
        call box%ids%put_flat(from_c(path), s, st, reals=x(c_order(s)))
        fortimas_ids_put_double = result_of(st)
    end function fortimas_ids_put_double

    integer(c_int) function fortimas_ids_put_int(ids, path, rank, shape, data) &
            bind(C, name="fortimas_ids_put_int")
        type(c_ptr), value :: ids, path, shape, data
        integer(c_int), value :: rank
        type(ids_box_t), pointer :: box
        integer(c_int32_t), pointer :: x(:)
        integer(int64), allocatable :: s(:)
        type(fortio_status_t) :: st

        box => ids_of(ids)
        s = shape_of(rank, shape)
        call c_f_pointer(data, x, [product(s)])
        call box%ids%put_flat(from_c(path), s, st, ints=x(c_order(s)))
        fortimas_ids_put_int = result_of(st)
    end function fortimas_ids_put_int

    integer(c_int) function fortimas_ids_put_complex(ids, path, rank, shape, data) &
            bind(C, name="fortimas_ids_put_complex")
        type(c_ptr), value :: ids, path, shape, data
        integer(c_int), value :: rank
        type(ids_box_t), pointer :: box
        complex(c_double), pointer :: x(:)
        integer(int64), allocatable :: s(:)
        type(fortio_status_t) :: st

        box => ids_of(ids)
        s = shape_of(rank, shape)
        call c_f_pointer(data, x, [product(s)])
        call box%ids%put_flat(from_c(path), s, st, cplx=x(c_order(s)))
        fortimas_ids_put_complex = result_of(st)
    end function fortimas_ids_put_complex

    integer(c_int) function fortimas_ids_put_string(ids, path, value) bind(C, name="fortimas_ids_put_string")
        type(c_ptr), value :: ids, path, value
        type(ids_box_t), pointer :: box
        type(fortio_status_t) :: st

        box => ids_of(ids)
        call box%ids%put(from_c(path), from_c(value), st)
        fortimas_ids_put_string = result_of(st)
    end function fortimas_ids_put_string

    integer(c_int) function fortimas_ids_put_strings(ids, path, count, values) &
            bind(C, name="fortimas_ids_put_strings")
        type(c_ptr), value :: ids, path, values
        integer(c_int64_t), value :: count
        type(ids_box_t), pointer :: box
        type(c_ptr), pointer :: p(:)
        type(string_t), allocatable :: s(:)
        type(fortio_status_t) :: st
        integer(int64) :: i

        box => ids_of(ids)
        allocate (s(count))
        if (count > 0) then
            call c_f_pointer(values, p, [count])
            do i = 1, count
                s(i) = from_c(p(i))
            end do
        end if
        call box%ids%put(from_c(path), s, st)
        fortimas_ids_put_strings = result_of(st)
    end function fortimas_ids_put_strings

    !> Leaf at `path` with `capacity` >= its element count, or an error code.
    integer(c_int) function leaf_for_copy(box, path, capacity, node) result(code)
        type(ids_box_t), intent(inout) :: box
        character(len=*), intent(in) :: path
        integer(c_int64_t), intent(in) :: capacity
        type(ids_node_t), pointer, intent(out) :: node

        code = 0
        node => box%ids%leaf(path)
        if (.not. associated(node)) then
            code = fail(FORTIO_ENOTFOUND, path // " is empty")
            return
        end if
        if (product(node%leaf%shape) > capacity) then
            code = fail(FORTIO_ERANGE, path // ": output array too small")
            node => null()
        end if
    end function leaf_for_copy

    integer(c_int) function fortimas_ids_get_double(ids, path, data, capacity) &
            bind(C, name="fortimas_ids_get_double")
        type(c_ptr), value :: ids, path, data
        integer(c_int64_t), value :: capacity
        type(ids_box_t), pointer :: box
        type(ids_node_t), pointer :: node
        real(c_double), pointer :: x(:)

        call c_f_pointer(ids, box)
        fortimas_ids_get_double = leaf_for_copy(box, from_c(path), capacity, node)
        if (.not. associated(node)) return
        if (.not. allocated(node%leaf%reals)) then
            fortimas_ids_get_double = fail(FORTIO_ETYPE, from_c(path) // " is not real")
            return
        end if
        call c_f_pointer(data, x, [capacity])
        x(c_order(node%leaf%shape)) = node%leaf%reals
    end function fortimas_ids_get_double

    integer(c_int) function fortimas_ids_get_int(ids, path, data, capacity) bind(C, name="fortimas_ids_get_int")
        type(c_ptr), value :: ids, path, data
        integer(c_int64_t), value :: capacity
        type(ids_box_t), pointer :: box
        type(ids_node_t), pointer :: node
        integer(c_int32_t), pointer :: x(:)

        call c_f_pointer(ids, box)
        fortimas_ids_get_int = leaf_for_copy(box, from_c(path), capacity, node)
        if (.not. associated(node)) return
        if (.not. allocated(node%leaf%ints)) then
            fortimas_ids_get_int = fail(FORTIO_ETYPE, from_c(path) // " is not integer")
            return
        end if
        call c_f_pointer(data, x, [capacity])
        x(c_order(node%leaf%shape)) = node%leaf%ints
    end function fortimas_ids_get_int

    integer(c_int) function fortimas_ids_get_complex(ids, path, data, capacity) &
            bind(C, name="fortimas_ids_get_complex")
        type(c_ptr), value :: ids, path, data
        integer(c_int64_t), value :: capacity
        type(ids_box_t), pointer :: box
        type(ids_node_t), pointer :: node
        complex(c_double), pointer :: x(:)

        call c_f_pointer(ids, box)
        fortimas_ids_get_complex = leaf_for_copy(box, from_c(path), capacity, node)
        if (.not. associated(node)) return
        if (.not. allocated(node%leaf%cplx)) then
            fortimas_ids_get_complex = fail(FORTIO_ETYPE, from_c(path) // " is not complex")
            return
        end if
        call c_f_pointer(data, x, [capacity])
        x(c_order(node%leaf%shape)) = node%leaf%cplx
    end function fortimas_ids_get_complex

    integer(c_int) function fortimas_ids_get_string(ids, path, buffer, capacity) &
            bind(C, name="fortimas_ids_get_string")
        type(c_ptr), value :: ids, path, buffer
        integer(c_size_t), value :: capacity

        fortimas_ids_get_string = fortimas_ids_get_strings(ids, path, 1_c_int64_t, buffer, capacity)
    end function fortimas_ids_get_string

    integer(c_int) function fortimas_ids_get_strings(ids, path, index, buffer, capacity) &
            bind(C, name="fortimas_ids_get_strings")
        type(c_ptr), value :: ids, path, buffer
        integer(c_int64_t), value :: index
        integer(c_size_t), value :: capacity
        type(ids_box_t), pointer :: box
        type(ids_node_t), pointer :: node

        call c_f_pointer(ids, box)
        node => box%ids%leaf(from_c(path))
        if (.not. associated(node)) then
            fortimas_ids_get_strings = fail(FORTIO_ENOTFOUND, from_c(path) // " is empty")
            return
        end if
        if (.not. allocated(node%leaf%strs)) then
            fortimas_ids_get_strings = fail(FORTIO_ETYPE, from_c(path) // " is not a string")
            return
        end if
        if (index < 1 .or. index > size(node%leaf%strs)) then
            fortimas_ids_get_strings = fail(FORTIO_ERANGE, from_c(path) // ": index out of range")
            return
        end if
        fortimas_ids_get_strings = to_c(node%leaf%strs(index)%str(), buffer, capacity)
    end function fortimas_ids_get_strings

    integer(c_int) function fortimas_ids_filled_count(ids, count) bind(C, name="fortimas_ids_filled_count")
        type(c_ptr), value :: ids
        integer(c_int64_t), intent(out) :: count
        type(ids_box_t), pointer :: box

        call c_f_pointer(ids, box)
        if (.not. allocated(box%filled)) box%filled = box%ids%filled()
        count = size(box%filled)
        fortimas_ids_filled_count = 0
    end function fortimas_ids_filled_count

    integer(c_int) function fortimas_ids_filled_path(ids, index, buffer, capacity) &
            bind(C, name="fortimas_ids_filled_path")
        type(c_ptr), value :: ids, buffer
        integer(c_int64_t), value :: index
        integer(c_size_t), value :: capacity
        type(ids_box_t), pointer :: box

        call c_f_pointer(ids, box)
        if (.not. allocated(box%filled)) box%filled = box%ids%filled()
        if (index < 0 .or. index >= size(box%filled)) then
            fortimas_ids_filled_path = fail(FORTIO_ERANGE, "filled path index out of range")
            return
        end if
        fortimas_ids_filled_path = to_c(box%filled(index + 1)%str(), buffer, capacity)
    end function fortimas_ids_filled_path

    ! ------------------------------------------------------------------ netCDF

    integer(c_int) function fortimas_netcdf_write(path, ids, occurrences, n) &
            bind(C, name="fortimas_netcdf_write")
        type(c_ptr), value :: path, ids, occurrences
        integer(c_int), value :: n
        type(c_ptr), pointer :: handles(:)
        integer(c_int), pointer :: occ(:)
        type(ids_box_t), pointer :: box
        type(h5_writer_t) :: w
        type(fortio_status_t) :: st
        integer :: k

        call w%create(from_c(path), st)
        if (.not. st%ok()) then
            fortimas_netcdf_write = result_of(st)
            return
        end if
        if (n > 0) then
            call c_f_pointer(ids, handles, [n])
            call c_f_pointer(occurrences, occ, [n])
            do k = 1, n
                box => ids_of(handles(k))
                call write_ids(w, box%ids, int(occ(k)), st)
                if (.not. st%ok()) exit
            end do
        end if
        if (st%ok()) then
            call w%close(st)
        end if
        fortimas_netcdf_write = result_of(st)
    end function fortimas_netcdf_write

    integer(c_int) function fortimas_netcdf_read(path, dd, name, occurrence, ids) &
            bind(C, name="fortimas_netcdf_read")
        type(c_ptr), value :: path, dd, name
        integer(c_int), value :: occurrence
        type(c_ptr), intent(out) :: ids
        type(dd_box_t), pointer :: dbox
        type(ids_box_t), pointer :: box
        type(h5_reader_t) :: r
        type(fortio_status_t) :: st, closing

        ids = c_null_ptr
        dbox => dd_of(dd)
        call r%open(from_c(path), st)
        if (.not. st%ok()) then
            fortimas_netcdf_read = result_of(st)
            return
        end if
        allocate (box)
        call box%ids%init(dbox%dd, from_c(name), st)
        if (st%ok()) call read_ids(r, box%ids, int(occurrence), st)
        call r%close(closing)
        fortimas_netcdf_read = result_of(st)
        if (fortimas_netcdf_read /= 0) then
            deallocate (box)
            return
        end if
        ids = c_loc(box)
    end function fortimas_netcdf_read

    integer(c_int) function fortimas_al_write(dir, ids, occurrences, n) bind(C, name="fortimas_al_write")
        type(c_ptr), value :: dir, ids, occurrences
        integer(c_int), value :: n
        type(c_ptr), pointer :: handles(:)
        integer(c_int), pointer :: occ(:)
        type(string_t), allocatable :: names(:)
        type(ids_box_t), pointer :: box
        type(fortio_status_t) :: st
        integer :: k

        call c_f_pointer(ids, handles, [n])
        call c_f_pointer(occurrences, occ, [n])
        allocate (names(n))
        do k = 1, n
            box => ids_of(handles(k))
            call write_al_ids(from_c(dir), box%ids, int(occ(k)), st)
            if (.not. st%ok()) exit
            names(k) = box%ids%name
        end do
        if (st%ok()) call write_al_master(from_c(dir), names, int(occ), st)
        fortimas_al_write = result_of(st)
    end function fortimas_al_write

    integer(c_int) function fortimas_al_read(dir, dd, name, occurrence, ids) bind(C, name="fortimas_al_read")
        type(c_ptr), value :: dir, dd, name
        integer(c_int), value :: occurrence
        type(c_ptr), intent(out) :: ids
        type(dd_box_t), pointer :: dbox
        type(ids_box_t), pointer :: box
        type(fortio_status_t) :: st

        ids = c_null_ptr
        dbox => dd_of(dd)
        allocate (box)
        call box%ids%init(dbox%dd, from_c(name), st)
        if (st%ok()) call read_al(from_c(dir), box%ids, int(occurrence), st)
        fortimas_al_read = result_of(st)
        if (fortimas_al_read /= 0) then
            deallocate (box)
            return
        end if
        ids = c_loc(box)
    end function fortimas_al_read

    ! the binding label must differ from the module name fortimas_convert, both
    ! being global identifiers
    integer(c_int) function fortimas_ids_convert(source, dd, bridge, identifier_dir, ids) &
            bind(C, name="fortimas_ids_convert")
        type(c_ptr), value :: source, dd, bridge, identifier_dir
        type(c_ptr), intent(out) :: ids
        type(ids_box_t), pointer :: from, box
        type(dd_box_t), pointer :: target_dd, bridge_dd
        type(fortio_status_t) :: st

        ids = c_null_ptr
        from => ids_of(source)
        target_dd => dd_of(dd)
        allocate (box)
        call box%ids%init(target_dd%dd, from%ids%name%str(), st)
        if (st%ok()) then
            if (c_associated(bridge)) then
                bridge_dd => dd_of(bridge)
                if (c_associated(identifier_dir)) then
                    call convert_ids(from%ids, box%ids, st, bridge=bridge_dd%dd, &
                        identifier_dir=from_c(identifier_dir))
                else
                    call convert_ids(from%ids, box%ids, st, bridge=bridge_dd%dd)
                end if
            else if (c_associated(identifier_dir)) then
                call convert_ids(from%ids, box%ids, st, identifier_dir=from_c(identifier_dir))
            else
                call convert_ids(from%ids, box%ids, st)
            end if
        end if
        fortimas_ids_convert = result_of(st)
        if (fortimas_ids_convert /= 0) then
            deallocate (box)
            return
        end if
        ids = c_loc(box)
    end function fortimas_ids_convert

end module fortimas_c
