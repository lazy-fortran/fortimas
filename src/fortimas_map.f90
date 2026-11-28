!> Hash map from text keys to positive integers (open addressing, FNV-1a).
module fortimas_map
    use, intrinsic :: iso_fortran_env, only: int32, int64
    use fortio_string, only: string_t, assignment(=), operator(==), len
    implicit none
    private

    type, public :: map_t
        private
        type(string_t), allocatable :: keys(:)
        integer, allocatable :: values(:)
        integer :: count = 0
    contains
        procedure :: set => map_set
        procedure :: get => map_get
        procedure :: size => map_size
    end type map_t

contains

    pure integer(int64) function fnv1a(key)
        character(len=*), intent(in) :: key
        integer :: i

        fnv1a = 2166136261_int64
        do i = 1, len(key)
            fnv1a = ieor(fnv1a, int(iachar(key(i:i)), int64))
            fnv1a = iand(fnv1a * 16777619_int64, 4294967295_int64)
        end do
    end function fnv1a

    integer function slot(keys, key)
        type(string_t), intent(in) :: keys(0:)
        character(len=*), intent(in) :: key
        integer(int64) :: mask

        mask = size(keys, kind=int64) - 1
        slot = int(iand(fnv1a(key), mask))
        do
            if (len(keys(slot)) == 0) return
            if (keys(slot) == key) return
            slot = int(iand(int(slot, int64) + 1, mask))
        end do
    end function slot

    recursive subroutine map_set(this, key, value)
        class(map_t), intent(inout) :: this
        character(len=*), intent(in) :: key
        integer, intent(in) :: value
        type(string_t), allocatable :: old_keys(:)
        integer, allocatable :: old_values(:)
        integer :: s, i

        if (len(key) == 0) error stop "fortimas_map: empty key"
        if (.not. allocated(this%keys)) then
            allocate (this%keys(0:63), this%values(0:63))
            this%values = 0
        end if
        if (2 * (this%count + 1) > size(this%keys)) then
            call move_alloc(this%keys, old_keys)
            call move_alloc(this%values, old_values)
            allocate (this%keys(0:2 * size(old_keys) - 1), this%values(0:2 * size(old_keys) - 1))
            this%values = 0
            this%count = 0
            do i = 0, size(old_keys) - 1
                if (len(old_keys(i)) > 0) call this%set(old_keys(i)%str(), old_values(i))
            end do
        end if
        s = slot(this%keys, key)
        if (len(this%keys(s)) == 0) then
            this%keys(s) = key
            this%count = this%count + 1
        end if
        this%values(s) = value
    end subroutine map_set

    !> Value of `key`, 0 if absent.
    integer function map_get(this, key)
        class(map_t), intent(in) :: this
        character(len=*), intent(in) :: key
        integer :: s

        map_get = 0
        if (.not. allocated(this%keys)) return
        if (len(key) == 0) return
        s = slot(this%keys, key)
        map_get = this%values(s)
    end function map_get

    integer function map_size(this)
        class(map_t), intent(in) :: this

        map_size = this%count
    end function map_size

end module fortimas_map
