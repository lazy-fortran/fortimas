!> IMAS Data Dictionary: the node tree of every IDS, read from an `IDSDef.xml`.
!>
!> Each IDS and each of its fields is a node. A node path is relative to its IDS and has
!> no array-of-structure indices, as in the Data Dictionary (`profiles_1d/grid/psi`).
!> Data types of DD 3 (`flt_1d_type`, ...) are mapped to their DD 4 names.
module fortimas_dd
    use, intrinsic :: iso_fortran_env, only: int64
    use fortio_status, only: fortio_status_t, FORTIO_EFORMAT, FORTIO_ENOTFOUND
    use fortio_string, only: string_t, string, assignment(=), operator(//), operator(==), &
        operator(/=), len
    use fortio_xml, only: xml_reader_t, XML_START, XML_END, XML_TEXT, XML_EOF, XML_ERROR
    use fortimas_map, only: map_t
    implicit none
    private

    !> Node kinds.
    integer, parameter, public :: DD_IDS = 0, DD_STRUCTURE = 1, DD_AOS = 2, DD_STR = 3, &
        DD_INT = 4, DD_FLT = 5, DD_CPX = 6
    integer, parameter, public :: DD_MAX_RANK = 6

    type, public :: dd_t
        type(string_t) :: version
        integer :: cocos = 0
        integer :: count = 0
        type(string_t), allocatable :: name(:), path(:)
        integer, allocatable :: ids(:), parent(:), first_child(:), next_sibling(:)
        !> Number of children and position of a node among its siblings (from 1).
        integer, allocatable :: nchildren(:), position(:)
        integer, allocatable :: kind(:), rank(:), maxoccur(:)
        type(string_t), allocatable :: units(:), documentation(:), access(:), timebase(:)
        type(string_t), allocatable :: lifecycle(:), introduced(:)
        !> coordinate(k, i) and same_as(k, i) for dimension k of node i.
        type(string_t), allocatable :: coordinate(:, :), same_as(:, :)
        type(string_t), allocatable :: nbc_version(:), nbc_description(:), nbc_previous_name(:)
        type(string_t), allocatable :: nbc_previous_type(:)
        type(string_t), allocatable :: cocos_label(:), cocos_expression(:)
        !> Quantities that may replace this node as coordinate (`;`-separated, DD 4).
        type(string_t), allocatable :: alternative(:)
        !> Identifier enumeration file of an identifier structure (`doc_identifier`).
        type(string_t), allocatable :: identifier(:)
        !> Index of the root node of every IDS, in file order.
        integer, allocatable :: roots(:)
        integer, allocatable, private :: last_child(:)
        type(map_t), private :: lookup
    contains
        procedure :: load => dd_load
        procedure :: extend => dd_extend
        procedure :: node => dd_node
        procedure :: ids_root => dd_ids_root
        procedure :: ids_names => dd_ids_names
        procedure :: children => dd_children
        procedure :: full_path => dd_full_path
        procedure :: kind_name => dd_kind_name
        procedure, private :: grow
        procedure, private :: add
    end type dd_t

    public :: strip_indices

contains

    subroutine grow(this)
        class(dd_t), intent(inout) :: this
        integer :: n

        n = 1024
        if (allocated(this%name)) n = 2 * size(this%name)
        call resize_s(this%name, n)
        call resize_s(this%path, n)
        call resize_i(this%ids, n)
        call resize_i(this%parent, n)
        call resize_i(this%first_child, n)
        call resize_i(this%next_sibling, n)
        call resize_i(this%nchildren, n)
        call resize_i(this%position, n)
        call resize_i(this%last_child, n)
        call resize_i(this%kind, n)
        call resize_i(this%rank, n)
        call resize_i(this%maxoccur, n)
        call resize_s(this%units, n)
        call resize_s(this%documentation, n)
        call resize_s(this%access, n)
        call resize_s(this%timebase, n)
        call resize_s(this%lifecycle, n)
        call resize_s(this%introduced, n)
        call resize_s2(this%coordinate, n)
        call resize_s2(this%same_as, n)
        call resize_s(this%nbc_version, n)
        call resize_s(this%nbc_description, n)
        call resize_s(this%nbc_previous_name, n)
        call resize_s(this%nbc_previous_type, n)
        call resize_s(this%cocos_label, n)
        call resize_s(this%cocos_expression, n)
        call resize_s(this%alternative, n)
        call resize_s(this%identifier, n)

    contains

        subroutine resize_s(a, m)
            type(string_t), allocatable, intent(inout) :: a(:)
            integer, intent(in) :: m
            type(string_t), allocatable :: b(:)

            allocate (b(m))
            if (allocated(a)) b(1:size(a)) = a
            call move_alloc(b, a)
        end subroutine resize_s

        subroutine resize_s2(a, m)
            type(string_t), allocatable, intent(inout) :: a(:, :)
            integer, intent(in) :: m
            type(string_t), allocatable :: b(:, :)

            allocate (b(DD_MAX_RANK, m))
            if (allocated(a)) b(:, 1:size(a, 2)) = a
            call move_alloc(b, a)
        end subroutine resize_s2

        subroutine resize_i(a, m)
            integer, allocatable, intent(inout) :: a(:)
            integer, intent(in) :: m
            integer, allocatable :: b(:)

            allocate (b(m))
            b = 0
            if (allocated(a)) b(1:size(a)) = a
            call move_alloc(b, a)
        end subroutine resize_i

    end subroutine grow

    !> New node below `parent` (0 for an IDS root).
    integer function add(this, parent) result(i)
        class(dd_t), intent(inout) :: this
        integer, intent(in) :: parent
        if (.not. allocated(this%name)) call this%grow()
        if (this%count == size(this%name)) call this%grow()
        this%count = this%count + 1
        i = this%count
        this%parent(i) = parent
        this%first_child(i) = 0
        this%next_sibling(i) = 0
        this%nchildren(i) = 0
        this%last_child(i) = 0
        this%position(i) = 0
        if (parent > 0) then
            this%ids(i) = this%ids(parent)
            if (this%first_child(parent) == 0) then
                this%first_child(parent) = i
            else
                this%next_sibling(this%last_child(parent)) = i
            end if
            this%last_child(parent) = i
            this%nchildren(parent) = this%nchildren(parent) + 1
            this%position(i) = this%nchildren(parent)
        end if
    end function add

    !> Add the nodes of the extension `path` to a loaded Data Dictionary.
    !>
    !> The extension has the layout of an `IDSDef.xml`. Its `IDS` and `field`
    !> elements name existing nodes by `name` and `path` and nest the new
    !> fields where they belong. Existing nodes are kept unchanged.
    subroutine dd_extend(this, path, status, documentation)
        class(dd_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        logical, intent(in), optional :: documentation

        if (this%count == 0) then
            call status%set(FORTIO_EFORMAT, "load a Data Dictionary before extending it")
            return
        end if
        call dd_load(this, path, status, documentation, extend=.true.)
    end subroutine dd_extend

    !> Read the Data Dictionary definition `path` (an `IDSDef.xml`).
    subroutine dd_load(this, path, status, documentation, extend)
        class(dd_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        !> Keep the documentation strings (default true).
        logical, intent(in), optional :: documentation
        logical, intent(in), optional :: extend
        type(xml_reader_t) :: xml
        integer :: event, current, i, k
        integer, allocatable :: roots(:)
        logical :: keep_doc, in_ids, extending
        type(string_t) :: text, data_type, key, attr_name

        keep_doc = .true.
        if (present(documentation)) keep_doc = documentation
        extending = .false.
        if (present(extend)) extending = extend
        call xml%open_file(path, status)
        if (.not. status%ok()) return
        allocate (roots(0))
        if (extending) roots = this%roots
        current = 0
        in_ids = .false.
        do
            event = xml%next()
            select case (event)
            case (XML_EOF)
                exit
            case (XML_ERROR)
                status = xml%status()
                return
            case (XML_START)
                if (extending .and. xml%depth() == 2 .and. xml%is("IDS")) then
                    key = xml%attribute("name")
                    i = this%lookup%get(key%str())
                    if (i > 0) then
                        current = i
                        in_ids = .true.
                        cycle
                    end if
                else if (extending .and. in_ids .and. xml%is("field")) then
                    key = this%name(this%ids(current)) // "/" // xml%attribute("path")
                    i = this%lookup%get(key%str())
                    if (i > 0) then
                        current = i
                        cycle
                    end if
                end if
                if (extending .and. xml%depth() == 2 .and. (xml%is("version") .or. xml%is("cocos"))) then
                    cycle
                else if (xml%depth() == 2 .and. xml%is("version")) then
                    event = xml%next()
                    if (event == XML_TEXT) then
                        text = xml%text()
                        this%version = text%strip()
                    end if
                else if (xml%depth() == 2 .and. xml%is("cocos")) then
                    event = xml%next()
                    if (event == XML_TEXT) then
                        text = xml%text()
                        this%cocos = int(text%to_int())
                    end if
                else if (xml%depth() == 2 .and. xml%is("IDS")) then
                    i = this%add(0)
                    this%ids(i) = i
                    this%kind(i) = DD_IDS
                    this%name(i) = xml%attribute("name")
                    this%path(i) = ""
                    this%maxoccur(i) = int(int_or(xml%attribute("maxoccur"), 0))
                    this%lifecycle(i) = xml%attribute("lifecycle_status")
                    this%access(i) = xml%attribute("type")
                    if (keep_doc) this%documentation(i) = xml%attribute("documentation")
                    roots = [roots, i]
                    call this%lookup%set(this%name(i)%str(), i)
                    current = i
                    in_ids = .true.
                else if (in_ids .and. xml%is("field")) then
                    i = this%add(current)
                    ! one pass over the attributes; most nodes carry only a few
                    do k = 1, xml%attribute_count()
                        attr_name = xml%attribute_name(k)
                        select case (attr_name%str())
                        case ("name")
                            this%name(i) = xml%attribute_value(k)
                        case ("path")
                            this%path(i) = xml%attribute_value(k)
                        case ("data_type")
                            data_type = xml%attribute_value(k)
                        case ("units")
                            this%units(i) = xml%attribute_value(k)
                        case ("documentation")
                            if (keep_doc) this%documentation(i) = xml%attribute_value(k)
                        case ("type")
                            this%access(i) = xml%attribute_value(k)
                        case ("timebasepath")
                            this%timebase(i) = xml%attribute_value(k)
                        case ("lifecycle_status")
                            this%lifecycle(i) = xml%attribute_value(k)
                        case ("introduced_after_version")
                            this%introduced(i) = xml%attribute_value(k)
                        case ("maxoccur")
                            this%maxoccur(i) = int(int_or(xml%attribute_value(k), 0))
                        case ("coordinate1", "coordinate2", "coordinate3", "coordinate4", &
                              "coordinate5", "coordinate6")
                            text = attr_name%slice(11, 11)
                            this%coordinate(int(text%to_int()), i) = xml%attribute_value(k)
                        case ("coordinate1_same_as", "coordinate2_same_as", "coordinate3_same_as", &
                              "coordinate4_same_as", "coordinate5_same_as", "coordinate6_same_as")
                            text = attr_name%slice(11, 11)
                            this%same_as(int(text%to_int()), i) = xml%attribute_value(k)
                        case ("change_nbc_version")
                            this%nbc_version(i) = xml%attribute_value(k)
                        case ("change_nbc_description")
                            this%nbc_description(i) = xml%attribute_value(k)
                        case ("change_nbc_previous_name")
                            this%nbc_previous_name(i) = xml%attribute_value(k)
                        case ("change_nbc_previous_type")
                            this%nbc_previous_type(i) = xml%attribute_value(k)
                        case ("cocos_label_transformation")
                            this%cocos_label(i) = xml%attribute_value(k)
                        case ("cocos_transformation_expression")
                            this%cocos_expression(i) = xml%attribute_value(k)
                        case ("alternative_coordinate1")
                            this%alternative(i) = xml%attribute_value(k)
                        case ("doc_identifier")
                            this%identifier(i) = xml%attribute_value(k)
                        end select
                    end do
                    ! DD 3 inherits units by name, as IMAS-Python resolves them
                    if (this%units(i) == "as_parent") this%units(i) = this%units(current)
                    call classify(data_type, this%kind(i), this%rank(i))
                    if (this%kind(i) < 0) then
                        call status%set(FORTIO_EFORMAT, "unknown data_type " // data_type%str() &
                            // " of " // this%path(i)%str())
                        return
                    end if
                    key = this%name(this%ids(i)) // "/" // this%path(i)
                    call this%lookup%set(key%str(), i)
                    current = i
                end if
            case (XML_END)
                if (in_ids .and. xml%is("field")) then
                    current = this%parent(current)
                else if (xml%is("IDS")) then
                    in_ids = .false.
                    current = 0
                end if
            end select
        end do
        this%roots = roots
        if (len(this%version) == 0 .and. .not. extending) then
            call status%set(FORTIO_EFORMAT, path // " has no Data Dictionary version")
            return
        end if
        call status%clear()

    contains

        integer(int64) function int_or(s, default)
            type(string_t), intent(in) :: s
            integer, intent(in) :: default
            logical :: ok

            int_or = s%to_int(ok)
            if (.not. ok) int_or = default
        end function int_or

    end subroutine dd_load

    !> Kind and rank of a DD `data_type`; kind -1 if unknown.
    subroutine classify(data_type, kind, rank)
        type(string_t), intent(in) :: data_type
        integer, intent(out) :: kind, rank
        type(string_t) :: t, part
        character(len=:), allocatable :: head
        logical :: ok

        t = data_type%lower()
        rank = 0
        select case (t%str())
        case ("structure")
            kind = DD_STRUCTURE
            return
        case ("struct_array")
            kind = DD_AOS
            rank = 1
            return
        case ("int_type")
            kind = DD_INT
            return
        case ("flt_type")
            kind = DD_FLT
            return
        case ("str_type")
            kind = DD_STR
            return
        case ("cpx_type")
            kind = DD_CPX
            return
        case ("flt_1d_type")
            kind = DD_FLT
            rank = 1
            return
        case ("int_1d_type")
            kind = DD_INT
            rank = 1
            return
        case ("str_1d_type")
            kind = DD_STR
            rank = 1
            return
        end select
        kind = -1
        if (len(t) /= 6) return
        part = t%slice(4, 4)
        if (part /= "_") return
        part = t%slice(6, 6)
        if (part /= "d") return
        part = t%slice(1, 3)
        head = part%str()
        select case (head)
        case ("str")
            kind = DD_STR
        case ("int")
            kind = DD_INT
        case ("flt")
            kind = DD_FLT
        case ("cpx")
            kind = DD_CPX
        end select
        t = t%slice(5, 5)
        rank = int(t%to_int(ok))
        if (.not. ok .or. rank > DD_MAX_RANK) kind = -1
    end subroutine classify

    !> Remove array-of-structure indices: `profiles_1d(2)/ion(1)/label` -> `profiles_1d/ion/label`.
    function strip_indices(path) result(out)
        character(len=*), intent(in) :: path
        type(string_t) :: out
        character(len=len(path)) :: buffer
        integer :: i, k, depth

        k = 0
        depth = 0
        do i = 1, len(path)
            if (path(i:i) == "(") then
                depth = depth + 1
            else if (path(i:i) == ")") then
                depth = depth - 1
            else if (depth == 0) then
                k = k + 1
                buffer(k:k) = path(i:i)
            end if
        end do
        out = buffer(1:k)
    end function strip_indices

    !> Node of `path` in IDS `ids`, 0 if absent; indices in `path` are ignored.
    integer function dd_node(this, ids, path)
        class(dd_t), intent(in) :: this
        character(len=*), intent(in) :: ids, path
        type(string_t) :: p

        p = strip_indices(path)
        if (p%starts_with("/")) p = p%slice(2)
        if (p%ends_with("/")) p = p%slice(1, -2)
        if (len(p) == 0) then
            dd_node = this%lookup%get(ids)
        else
            p = ids // "/" // p
            dd_node = this%lookup%get(p%str())
        end if
    end function dd_node

    integer function dd_ids_root(this, ids)
        class(dd_t), intent(in) :: this
        character(len=*), intent(in) :: ids

        dd_ids_root = this%lookup%get(ids)
    end function dd_ids_root

    function dd_ids_names(this) result(names)
        class(dd_t), intent(in) :: this
        type(string_t), allocatable :: names(:)

        names = this%name(this%roots)
    end function dd_ids_names

    function dd_children(this, i) result(nodes)
        class(dd_t), intent(in) :: this
        integer, intent(in) :: i
        integer, allocatable :: nodes(:)
        integer :: c

        allocate (nodes(0))
        c = this%first_child(i)
        do while (c /= 0)
            nodes = [nodes, c]
            c = this%next_sibling(c)
        end do
    end function dd_children

    !> `ids/path` of node `i`.
    function dd_full_path(this, i) result(p)
        class(dd_t), intent(in) :: this
        integer, intent(in) :: i
        type(string_t) :: p

        if (this%kind(i) == DD_IDS) then
            p = this%name(i)
        else
            p = this%name(this%ids(i)) // "/" // this%path(i)
        end if
    end function dd_full_path

    !> DD 4 `data_type` name of node `i` (`FLT_2D`, `structure`, ...).
    function dd_kind_name(this, i) result(t)
        class(dd_t), intent(in) :: this
        integer, intent(in) :: i
        type(string_t) :: t
        character(len=3), parameter :: base(3:6) = ["STR", "INT", "FLT", "CPX"]

        select case (this%kind(i))
        case (DD_IDS)
            t = "IDS"
        case (DD_STRUCTURE)
            t = "structure"
        case (DD_AOS)
            t = "struct_array"
        case default
            t = base(this%kind(i)) // "_" // string(this%rank(i)) // "D"
        end select
    end function dd_kind_name

end module fortimas_dd
