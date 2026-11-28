!> An IDS in memory: a tree of structures, arrays of structures and typed leaves that
!> follows the Data Dictionary node tree.
!>
!> Paths are relative to the IDS and give array-of-structure elements counted from 1:
!> `profiles_1d(2)/ion(1)/temperature`. Leaf arrays keep the Data Dictionary dimension
!> order as Fortran dimensions (coordinate1 first). Integers are 32-bit, as in the DD.
module fortimas_ids
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio_status, only: fortio_status_t, FORTIO_ENOTFOUND, FORTIO_ETYPE, FORTIO_ESHAPE, &
        FORTIO_ESTATE
    use fortio_string, only: string_t, string, join, assignment(=), operator(//), &
        operator(==), operator(/=), len
    use fortimas_dd, only: dd_t, DD_IDS, DD_STRUCTURE, DD_AOS, DD_STR, DD_INT, DD_FLT, DD_CPX
    implicit none
    private

    type, public :: leaf_t
        integer(int64), allocatable :: shape(:)
        integer(int32), allocatable :: ints(:)
        real(real64), allocatable :: reals(:)
        complex(real64), allocatable :: cplx(:)
        type(string_t), allocatable :: strs(:)
    end type leaf_t

    type, public :: ids_node_t
        integer :: dd = 0
        !> Children of a structure, at the position of their DD node among its siblings.
        type(ids_node_t), allocatable :: fields(:)
        !> Elements of an array of structures.
        type(ids_node_t), allocatable :: items(:)
        type(leaf_t), allocatable :: leaf
    end type ids_node_t

    type, public :: ids_t
        type(dd_t), pointer :: dd => null()
        type(string_t) :: name
        type(ids_node_t) :: root
    contains
        procedure :: init => ids_init
        procedure :: has => ids_has
        procedure :: count => ids_count
        procedure :: resize => ids_resize
        procedure :: shape => ids_shape
        procedure :: node => ids_node
        procedure :: filled => ids_filled
        procedure, private :: put_real => ids_put_real
        procedure, private :: put_int => ids_put_int
        procedure, private :: put_complex => ids_put_complex
        procedure, private :: put_strings => ids_put_strings
        procedure, private :: put_text => ids_put_text
        generic :: put => put_real, put_int, put_complex, put_strings, put_text
        procedure, private :: get_real => ids_get_real
        procedure, private :: get_int => ids_get_int
        procedure, private :: get_complex => ids_get_complex
        procedure, private :: get_strings => ids_get_strings
        procedure, private :: get_text => ids_get_text
        generic :: get => get_real, get_int, get_complex, get_strings, get_text
        !> Scalars into non-allocatable variables: gfortran 16 loses the
        !> allocation of an allocatable scalar passed to the assumed-rank `get`.
        procedure, private :: get_real_scalar => ids_get_real_scalar
        procedure, private :: get_int_scalar => ids_get_int_scalar
        generic :: get_scalar => get_real_scalar, get_int_scalar
        procedure :: put_flat => ids_put_flat
        procedure :: leaf => ids_leaf
        procedure :: node_pointer => ids_node_pointer
        procedure, private :: walk
    end type ids_t

    type :: step_t
        type(string_t) :: name
        integer :: index = 0
    end type step_t

    public :: parse_path

contains

    subroutine ids_init(this, dd, name, status)
        class(ids_t), intent(inout) :: this
        type(dd_t), target, intent(in) :: dd
        character(len=*), intent(in) :: name
        type(fortio_status_t), intent(inout) :: status
        integer :: root

        root = dd%ids_root(name)
        if (root == 0) then
            call status%set(FORTIO_ENOTFOUND, "no IDS " // name // " in Data Dictionary " // &
                dd%version%str())
            return
        end if
        this%dd => dd
        this%name = name
        this%root = ids_node_t()
        this%root%dd = root
        call status%clear()
    end subroutine ids_init

    !> Steps of `path`; index 0 where none is given. `ok` is false for malformed paths.
    subroutine parse_path(path, steps, ok)
        character(len=*), intent(in) :: path
        type(step_t), allocatable, intent(out) :: steps(:)
        logical, intent(out) :: ok
        type(string_t) :: p, part, inner
        type(string_t), allocatable :: parts(:)
        integer :: i, open_at, n
        logical :: good

        p = path
        parts = p%split("/")
        allocate (steps(0))
        ok = .true.
        do i = 1, size(parts)
            part = parts(i)
            if (part == "") cycle
            open_at = part%find("(")
            if (open_at == 0) then
                steps = [steps, step_t(part, 0)]
                cycle
            end if
            if (.not. part%ends_with(")")) then
                ok = .false.
                return
            end if
            inner = part%slice(open_at + 1, -2)
            n = int(inner%to_int(good))
            if (.not. good .or. n < 1) then
                ok = .false.
                return
            end if
            steps = [steps, step_t(part%slice(1, open_at - 1), n)]
        end do
    end subroutine parse_path

    !> Child of DD node `parent` named `name`, 0 if none.
    integer function child_named(dd, parent, name)
        type(dd_t), intent(in) :: dd
        integer, intent(in) :: parent
        type(string_t), intent(in) :: name

        child_named = dd%first_child(parent)
        do while (child_named /= 0)
            if (dd%name(child_named) == name) return
            child_named = dd%next_sibling(child_named)
        end do
    end function child_named

    !> Walk to `path`; with `create`, missing structures, elements and leaves are added.
    !> `target` points at the node reached, or is null.
    subroutine walk(this, path, create, target, status, want_aos)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        logical, intent(in) :: create
        type(ids_node_t), pointer, intent(out) :: target
        type(fortio_status_t), intent(inout) :: status
        !> The path ends at an array of structures itself (no index on the last step).
        logical, intent(in), optional :: want_aos
        type(step_t), allocatable :: steps(:)
        type(ids_node_t), pointer :: here
        type(ids_node_t), allocatable :: grown(:)
        integer :: k, c, pos, nfields
        logical :: ok, aos_end

        target => null()
        call status%clear()
        if (.not. associated(this%dd)) then
            call status%set(FORTIO_ESTATE, "IDS is not initialised")
            return
        end if
        aos_end = .false.
        if (present(want_aos)) aos_end = want_aos
        call parse_path(path, steps, ok)
        if (.not. ok) then
            call status%set(FORTIO_ENOTFOUND, "malformed path " // path)
            return
        end if
        here => this%root
        do k = 1, size(steps)
            c = child_named(this%dd, here%dd, steps(k)%name)
            if (c == 0) then
                call status%set(FORTIO_ENOTFOUND, this%name%str() // "/" // path // &
                    " is not in Data Dictionary " // this%dd%version%str())
                return
            end if
            nfields = this%dd%nchildren(here%dd)
            if (.not. allocated(here%fields)) then
                if (.not. create) return
                allocate (here%fields(nfields))
            end if
            pos = this%dd%position(c)
            here => here%fields(pos)
            if (here%dd == 0) then
                if (.not. create) return
                here%dd = c
            end if
            if (this%dd%kind(c) == DD_AOS) then
                if (steps(k)%index == 0) then
                    if (k == size(steps) .and. aos_end) exit
                    call status%set(FORTIO_ENOTFOUND, path // ": " // steps(k)%name%str() // &
                        " needs an index")
                    return
                end if
                if (.not. allocated(here%items)) then
                    if (.not. create) return
                    allocate (here%items(0))
                end if
                if (steps(k)%index > size(here%items)) then
                    if (.not. create) return
                    allocate (grown(steps(k)%index))
                    grown(1:size(here%items)) = here%items
                    grown(size(here%items) + 1:)%dd = c
                    call move_alloc(grown, here%items)
                end if
                here => here%items(steps(k)%index)
            else if (steps(k)%index /= 0) then
                call status%set(FORTIO_ENOTFOUND, path // ": " // steps(k)%name%str() // &
                    " is not an array of structures")
                return
            end if
        end do
        target => here
        call status%clear()
    end subroutine walk

    !> DD node of `path`, 0 if not in the Data Dictionary.
    integer function ids_node(this, path)
        class(ids_t), intent(in) :: this
        character(len=*), intent(in) :: path

        ids_node = this%dd%node(this%name%str(), path)
    end function ids_node

    !> True if `path` holds data (a filled leaf or at least one element).
    logical function ids_has(this, path)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        type(ids_node_t), pointer :: n
        type(fortio_status_t) :: st

        ids_has = .false.
        call this%walk(path, .false., n, st, want_aos=.true.)
        if (.not. associated(n)) return
        if (allocated(n%leaf)) then
            ids_has = .true.
        else if (allocated(n%items)) then
            ids_has = size(n%items) > 0
        else if (allocated(n%fields)) then
            ids_has = any(n%fields%dd /= 0)
        end if
    end function ids_has

    !> Number of elements of the array of structures at `path`.
    integer function ids_count(this, path)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        type(ids_node_t), pointer :: n
        type(fortio_status_t) :: st

        ids_count = 0
        call this%walk(path, .false., n, st, want_aos=.true.)
        if (.not. associated(n)) return
        if (allocated(n%items)) ids_count = size(n%items)
    end function ids_count

    !> Set the number of elements of the array of structures at `path`.
    subroutine ids_resize(this, path, n, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        integer, intent(in) :: n
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node
        type(ids_node_t), allocatable :: grown(:)
        integer :: keep

        call this%walk(path, .true., node, status, want_aos=.true.)
        if (.not. status%ok()) return
        if (this%dd%kind(node%dd) /= DD_AOS) then
            call status%set(FORTIO_ETYPE, path // " is not an array of structures")
            return
        end if
        if (.not. allocated(node%items)) allocate (node%items(0))
        allocate (grown(n))
        keep = min(n, size(node%items))
        grown(1:keep) = node%items(1:keep)
        grown(keep + 1:)%dd = node%dd
        call move_alloc(grown, node%items)
    end subroutine ids_resize

    !> Shape of the leaf at `path`; empty for scalars and unfilled leaves.
    function ids_shape(this, path) result(dims)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        integer(int64), allocatable :: dims(:)
        type(ids_node_t), pointer :: n
        type(fortio_status_t) :: st

        allocate (dims(0))
        call this%walk(path, .false., n, st)
        if (.not. associated(n)) return
        if (allocated(n%leaf)) dims = n%leaf%shape
    end function ids_shape

    !> Leaf node at `path` with kind and rank checked against the Data Dictionary.
    subroutine leaf_for_put(this, path, kind, rank, node, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        integer, intent(in) :: kind, rank
        type(ids_node_t), pointer, intent(out) :: node
        type(fortio_status_t), intent(inout) :: status
        integer :: d
        type(string_t) :: dd_kind

        call this%walk(path, .true., node, status)
        if (.not. status%ok()) return
        d = node%dd
        if (this%dd%kind(d) /= kind .or. this%dd%rank(d) /= rank) then
            dd_kind = this%dd%kind_name(d)
            call status%set(FORTIO_ETYPE, path // " is " // dd_kind%str() // &
                ", not " // kind_text(kind, rank))
            node => null()
            return
        end if
        if (allocated(node%leaf)) deallocate (node%leaf)
        allocate (node%leaf)
    end subroutine leaf_for_put

    function kind_text(kind, rank) result(t)
        integer, intent(in) :: kind, rank
        character(len=:), allocatable :: t
        type(string_t) :: s
        character(len=3), parameter :: base(3:6) = ["STR", "INT", "FLT", "CPX"]

        s = base(kind) // "_" // string(rank) // "D"
        t = s%str()
    end function kind_text

    subroutine ids_put_real(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        real(real64), intent(in) :: x(..)
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        call leaf_for_put(this, path, DD_FLT, rank(x), node, status)
        if (.not. status%ok()) return
        node%leaf%shape = shape(x, kind=int64)
        select rank (x)
        rank (0)
            node%leaf%reals = [x]
        rank (1)
            ! reshape gives lower bound 1 whatever the bounds of the actual argument
            node%leaf%reals = reshape(x, [size(x)])
        rank (2)
            node%leaf%reals = reshape(x, [size(x)])
        rank (3)
            node%leaf%reals = reshape(x, [size(x)])
        rank (4)
            node%leaf%reals = reshape(x, [size(x)])
        rank (5)
            node%leaf%reals = reshape(x, [size(x)])
        rank (6)
            node%leaf%reals = reshape(x, [size(x)])
        end select
    end subroutine ids_put_real

    subroutine ids_put_int(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        integer(int32), intent(in) :: x(..)
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        call leaf_for_put(this, path, DD_INT, rank(x), node, status)
        if (.not. status%ok()) return
        node%leaf%shape = shape(x, kind=int64)
        select rank (x)
        rank (0)
            node%leaf%ints = [x]
        rank (1)
            ! reshape gives lower bound 1 whatever the bounds of the actual argument
            node%leaf%ints = reshape(x, [size(x)])
        rank (2)
            node%leaf%ints = reshape(x, [size(x)])
        rank (3)
            node%leaf%ints = reshape(x, [size(x)])
        end select
    end subroutine ids_put_int

    subroutine ids_put_complex(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        complex(real64), intent(in) :: x(..)
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        call leaf_for_put(this, path, DD_CPX, rank(x), node, status)
        if (.not. status%ok()) return
        node%leaf%shape = shape(x, kind=int64)
        select rank (x)
        rank (0)
            node%leaf%cplx = [x]
        rank (1)
            ! reshape gives lower bound 1 whatever the bounds of the actual argument
            node%leaf%cplx = reshape(x, [size(x)])
        rank (2)
            node%leaf%cplx = reshape(x, [size(x)])
        rank (3)
            node%leaf%cplx = reshape(x, [size(x)])
        rank (4)
            node%leaf%cplx = reshape(x, [size(x)])
        rank (5)
            node%leaf%cplx = reshape(x, [size(x)])
        rank (6)
            node%leaf%cplx = reshape(x, [size(x)])
        end select
    end subroutine ids_put_complex

    !> A STR_1D leaf.
    subroutine ids_put_strings(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        type(string_t), intent(in) :: x(:)
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        call leaf_for_put(this, path, DD_STR, 1, node, status)
        if (.not. status%ok()) return
        node%leaf%shape = [size(x, kind=int64)]
        node%leaf%strs = x
    end subroutine ids_put_strings

    !> A STR_0D leaf.
    subroutine ids_put_text(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        character(len=*), intent(in) :: x
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        call leaf_for_put(this, path, DD_STR, 0, node, status)
        if (.not. status%ok()) return
        allocate (node%leaf%shape(0))
        node%leaf%strs = [string(x)]
    end subroutine ids_put_text

    !> Leaf at `path` from values in Fortran order with DD-order `shape`; exactly one of
    !> `reals`, `ints`, `cplx`, `strs` matching the node's kind.
    subroutine ids_put_flat(this, path, shape, status, reals, ints, cplx, strs)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: shape(:)
        type(fortio_status_t), intent(inout) :: status
        real(real64), intent(in), optional :: reals(:)
        integer(int32), intent(in), optional :: ints(:)
        complex(real64), intent(in), optional :: cplx(:)
        type(string_t), intent(in), optional :: strs(:)
        type(ids_node_t), pointer :: node
        integer :: kind
        integer(int64) :: n

        kind = 0
        n = -1
        if (present(reals)) then
            kind = DD_FLT
            n = size(reals)
        else if (present(ints)) then
            kind = DD_INT
            n = size(ints)
        else if (present(cplx)) then
            kind = DD_CPX
            n = size(cplx)
        else if (present(strs)) then
            kind = DD_STR
            n = size(strs)
        end if
        if (n /= product(shape)) then
            call status%set(FORTIO_ESHAPE, path // ": shape does not match the values")
            return
        end if
        call leaf_for_put(this, path, kind, size(shape), node, status)
        if (.not. status%ok()) return
        node%leaf%shape = shape
        if (present(reals)) node%leaf%reals = reals
        if (present(ints)) node%leaf%ints = ints
        if (present(cplx)) node%leaf%cplx = cplx
        if (present(strs)) node%leaf%strs = strs
    end subroutine ids_put_flat

    !> Node at `path` (a structure, a structure element or a leaf), or null.
    function ids_node_pointer(this, path) result(node)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        type(ids_node_t), pointer :: node
        type(fortio_status_t) :: st

        call this%walk(path, .false., node, st)
    end function ids_node_pointer

    !> Filled leaf at `path`, or null.
    function ids_leaf(this, path) result(node)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        type(ids_node_t), pointer :: node
        type(fortio_status_t) :: st

        call this%walk(path, .false., node, st)
        if (associated(node)) then
            if (.not. allocated(node%leaf)) node => null()
        end if
    end function ids_leaf

    !> Filled leaf at `path` of the expected kind and rank, or null with a status.
    subroutine leaf_for_get(this, path, kind, rank, node, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        integer, intent(in) :: kind, rank
        type(ids_node_t), pointer, intent(out) :: node
        type(fortio_status_t), intent(inout) :: status
        integer :: d
        type(string_t) :: dd_kind

        d = this%node(path)
        if (d == 0) then
            call status%set(FORTIO_ENOTFOUND, this%name%str() // "/" // path // &
                " is not in Data Dictionary " // this%dd%version%str())
            node => null()
            return
        end if
        if (this%dd%kind(d) /= kind .or. this%dd%rank(d) /= rank) then
            dd_kind = this%dd%kind_name(d)
            call status%set(FORTIO_ETYPE, path // " is " // dd_kind%str() // &
                ", not " // kind_text(kind, rank))
            node => null()
            return
        end if
        call this%walk(path, .false., node, status)
        if (.not. status%ok()) return
        if (associated(node)) then
            if (.not. allocated(node%leaf)) node => null()
        end if
        if (.not. associated(node)) call status%set(FORTIO_ENOTFOUND, path // " is empty")
    end subroutine leaf_for_get

    subroutine ids_get_real(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        real(real64), allocatable, intent(out) :: x(..)
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node
        integer(int64), allocatable :: s(:)

        call leaf_for_get(this, path, DD_FLT, rank(x), node, status)
        if (.not. status%ok()) return
        s = node%leaf%shape
        select rank (x)
        rank (0)
            x = node%leaf%reals(1)
        rank (1)
            x = node%leaf%reals
        rank (2)
            x = reshape(node%leaf%reals, [s(1), s(2)])
        rank (3)
            x = reshape(node%leaf%reals, [s(1), s(2), s(3)])
        rank (4)
            x = reshape(node%leaf%reals, [s(1), s(2), s(3), s(4)])
        rank (5)
            x = reshape(node%leaf%reals, [s(1), s(2), s(3), s(4), s(5)])
        rank (6)
            x = reshape(node%leaf%reals, [s(1), s(2), s(3), s(4), s(5), s(6)])
        end select
    end subroutine ids_get_real

    subroutine ids_get_real_scalar(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        real(real64), intent(out) :: x
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        x = 0
        call leaf_for_get(this, path, DD_FLT, 0, node, status)
        if (status%ok()) x = node%leaf%reals(1)
    end subroutine ids_get_real_scalar

    subroutine ids_get_int_scalar(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        integer(int32), intent(out) :: x
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        x = 0
        call leaf_for_get(this, path, DD_INT, 0, node, status)
        if (status%ok()) x = node%leaf%ints(1)
    end subroutine ids_get_int_scalar

    subroutine ids_get_int(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        integer(int32), allocatable, intent(out) :: x(..)
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node
        integer(int64), allocatable :: s(:)

        call leaf_for_get(this, path, DD_INT, rank(x), node, status)
        if (.not. status%ok()) return
        s = node%leaf%shape
        select rank (x)
        rank (0)
            x = node%leaf%ints(1)
        rank (1)
            x = node%leaf%ints
        rank (2)
            x = reshape(node%leaf%ints, [s(1), s(2)])
        rank (3)
            x = reshape(node%leaf%ints, [s(1), s(2), s(3)])
        end select
    end subroutine ids_get_int

    subroutine ids_get_complex(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        complex(real64), allocatable, intent(out) :: x(..)
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node
        integer(int64), allocatable :: s(:)

        call leaf_for_get(this, path, DD_CPX, rank(x), node, status)
        if (.not. status%ok()) return
        s = node%leaf%shape
        select rank (x)
        rank (0)
            x = node%leaf%cplx(1)
        rank (1)
            x = node%leaf%cplx
        rank (2)
            x = reshape(node%leaf%cplx, [s(1), s(2)])
        rank (3)
            x = reshape(node%leaf%cplx, [s(1), s(2), s(3)])
        rank (4)
            x = reshape(node%leaf%cplx, [s(1), s(2), s(3), s(4)])
        rank (5)
            x = reshape(node%leaf%cplx, [s(1), s(2), s(3), s(4), s(5)])
        rank (6)
            x = reshape(node%leaf%cplx, [s(1), s(2), s(3), s(4), s(5), s(6)])
        end select
    end subroutine ids_get_complex

    subroutine ids_get_strings(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        type(string_t), allocatable, intent(out) :: x(:)
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        call leaf_for_get(this, path, DD_STR, 1, node, status)
        if (.not. status%ok()) return
        x = node%leaf%strs
    end subroutine ids_get_strings

    subroutine ids_get_text(this, path, x, status)
        class(ids_t), intent(inout), target :: this
        character(len=*), intent(in) :: path
        type(string_t), intent(out) :: x
        type(fortio_status_t), intent(inout) :: status
        type(ids_node_t), pointer :: node

        call leaf_for_get(this, path, DD_STR, 0, node, status)
        if (.not. status%ok()) return
        x = node%leaf%strs(1)
    end subroutine ids_get_text

    !> Paths of all filled leaves, with element indices, in Data Dictionary order.
    function ids_filled(this) result(paths)
        class(ids_t), intent(in) :: this
        type(string_t), allocatable :: paths(:)

        allocate (paths(0))
        call visit(this%root, string(""))

    contains

        recursive subroutine visit(n, prefix)
            type(ids_node_t), intent(in) :: n
            type(string_t), intent(in) :: prefix
            integer :: i
            type(string_t) :: p

            if (allocated(n%leaf)) then
                paths = [paths, prefix]
                return
            end if
            if (.not. allocated(n%fields)) return
            do i = 1, size(n%fields)
                if (n%fields(i)%dd == 0) cycle
                if (len(prefix) == 0) then
                    p = this%dd%name(n%fields(i)%dd)
                else
                    p = prefix // "/" // this%dd%name(n%fields(i)%dd)
                end if
                if (this%dd%kind(n%fields(i)%dd) == DD_AOS) then
                    call visit_items(n%fields(i), p)
                else
                    call visit(n%fields(i), p)
                end if
            end do
        end subroutine visit

        recursive subroutine visit_items(n, prefix)
            type(ids_node_t), intent(in) :: n
            type(string_t), intent(in) :: prefix
            integer :: j

            if (.not. allocated(n%items)) return
            do j = 1, size(n%items)
                call visit(n%items(j), prefix // "(" // string(j) // ")")
            end do
        end subroutine visit_items

    end function ids_filled

end module fortimas_ids
