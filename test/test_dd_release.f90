!> Every node of the released Data Dictionaries in FORTIMAS_DD_DIR against ElementTree.
program test_dd_release
    use fortio_status, only: fortio_status_t
    use fortio_string, only: string_t, string, join, assignment(=), operator(//), len
    use fortimas_dd, only: dd_t, DD_IDS, DD_MAX_RANK
    implicit none

    character(len=4096) :: dir
    character(len=*), parameter :: versions(2) = ["3.42.2", "4.1.1 "]
    integer :: n, v, exit_code
    logical :: present
    type(string_t) :: xml, dump

    call get_environment_variable("FORTIMAS_DD_DIR", dir, n)
    if (n == 0) then
        print "(a)", "FORTIMAS_DD_DIR not set, released Data Dictionaries not checked"
        stop 77
    end if
    do v = 1, size(versions)
        xml = dir(1:n) // "/" // trim(versions(v)) // ".xml"
        inquire (file=xml%str(), exist=present)
        if (.not. present) error stop "missing " // xml%str()
        dump = "build/fortimas-dd-" // trim(versions(v)) // ".txt"
        call write_dump(xml, dump)
        call execute_command_line("python3 test/fixtures/dd_oracle.py " // xml%str() // " " // &
            dump%str(), exitstat=exit_code)
        if (exit_code /= 0) error stop "fortimas and ElementTree differ for " // xml%str()
    end do

contains

    subroutine write_dump(xml, dump)
        type(string_t), intent(in) :: xml, dump
        type(dd_t) :: dd
        type(fortio_status_t) :: st
        integer :: unit, i, k
        integer(8) :: c0, c1, rate

        call system_clock(c0, rate)
        call dd%load(xml%str(), st)
        call system_clock(c1)
        if (.not. st%ok()) error stop st%message
        print "(a,a,i0,a,f0.2,a)", xml%str(), ": ", dd%count, " nodes in ", real(c1 - c0) / rate, " s"
        open (newunit=unit, file=dump%str(), status="replace", action="write", access="stream", &
              form="unformatted")
        call put(unit, "version " // dd%version // " cocos " // string(dd%cocos))
        do i = 1, dd%count
            if (dd%kind(i) == DD_IDS) then
                call put(unit, "IDS " // dd%name(i))
            else
                call put(unit, dd%full_path(i) // " " // dd%kind_name(i) // " [" // dd%units(i) // "] [" &
                    // trimmed(join([(dd%coordinate(k, i), k = 1, DD_MAX_RANK)], " ")) // "] [" // dd%cocos_label(i) // "] [" &
                    // dd%nbc_previous_name(i) // "]")
            end if
        end do
        close (unit)
    end subroutine write_dump

    subroutine put(unit, line)
        integer, intent(in) :: unit
        type(string_t), intent(in) :: line

        write (unit) line%str() // achar(10)
    end subroutine put

    function trimmed(s) result(t)
        type(string_t), intent(in) :: s
        type(string_t) :: t

        t = s%rstrip()
    end function trimmed

end program test_dd_release
