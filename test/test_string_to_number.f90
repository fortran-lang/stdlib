module test_string_to_number
    use stdlib_kinds, only: sp, dp, xdp, qp, int8, int16, int32, int64
    use stdlib_str2num, only: to_num, to_num_base, to_num_from_stream
    use testdrive, only : new_unittest, unittest_type, error_type, check
    implicit none
    
contains

    !> Collect all exported unit tests
    subroutine collect_string_to_number(testsuite)
        !> Collection of tests
        type(unittest_type), allocatable, intent(out) :: testsuite(:)

        testsuite = [ &
            new_unittest("to_sp", test_to_sp), &
            new_unittest("to_dp", test_to_dp), &
            new_unittest("to_num_base", test_to_num_base), &
            new_unittest("to_num_from_stream", test_to_num_from_stream) &
            , new_unittest("to_int8", test_to_int8) &
            , new_unittest("to_int16", test_to_int16) &
            , new_unittest("to_int32", test_to_int32) &
            , new_unittest("to_int64", test_to_int64) &
            ]
    end subroutine collect_string_to_number

    subroutine test_to_sp(error)
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: wp = sp

        call check(error, ucheck("1.234"))
        if (allocated(error)) return

        call check(error, ucheck("1.E1"))
        if (allocated(error)) return

        call check(error, ucheck("1e0"))
        if (allocated(error)) return

        call check(error, ucheck("0.1234E0"))
        if (allocated(error)) return

        call check(error, ucheck("12.34E0"))
        if (allocated(error)) return

        call check(error, ucheck("0.34E2"))
        if (allocated(error)) return

        call check(error, ucheck(".34e0"))
        if (allocated(error)) return

        call check(error, ucheck("34.E1"))
        if (allocated(error)) return

        call check(error, ucheck("-34.5E1"))
        if (allocated(error)) return

        call check(error, ucheck("0.0021E10"))
        if (allocated(error)) return

        call check(error, ucheck("12.21e-1"))
        if (allocated(error)) return

        call check(error, ucheck("12.21e+001 "))
        if (allocated(error)) return

        call check(error, ucheck("-1"))
        if (allocated(error)) return

        call check(error, ucheck("+1"))
        if (allocated(error)) return

        call check(error, ucheck("+1.234"))
        if (allocated(error)) return

        call check(error, ucheck(" -0.23317260678539647E-01 "))
        if (allocated(error)) return

        call check(error, ucheck(" 2.5647869e-003 "//char(13)//char(10)))
        if (allocated(error)) return

        call check(error, ucheck("1.-3"))
        if (allocated(error)) return

        call check(error, ucheck("Inf"))
        if (allocated(error)) return

        call check(error, ucheck("-Inf"))
        if (allocated(error)) return

        call check(error, ucheck("NaN"))
        if (allocated(error)) return

        call check(error, ucheck("0.123456789123456789123456789123456789"))
        if (allocated(error)) return

        call check(error, ucheck("1234567890123456789012345678901234567890-9") )
        if (allocated(error)) return

        call check(error, ucheck("123456.78901234567890123456789012345678901234567890+2") )
        if (allocated(error)) return

        call check(error, ucheck("0.140129846432481707092372958328991613128026194187651577"//&
        &                        "175706828388979108268586060148663818836212158203125E-44"))
        if (allocated(error)) return

        call check(error, ucheck("5.405355598523852356954817904851589E-0002"))
        if (allocated(error)) return

        call check(error, ucheck("12345678901234567890.5e-10"))
        if (allocated(error)) return

        call check(error, ucheck("1234567890123456789012345678901234567890.5e-30"))
        if (allocated(error)) return

        call check(error, ucheck("0.000000000000000001234567"))
        if (allocated(error)) return

        call check(error, ucheck("000000000000000000001.5"))
        if (allocated(error)) return

        call check(error, ucheck("0.99999999999999999999"))
        if (allocated(error)) return

        call check(error, ucheck("9999999999999999999"))
        if (allocated(error)) return

        call check(error, ucheck("1e-310"))
        if (allocated(error)) return

        call check(error, ucheck("3.456789012345678e-308"))
        if (allocated(error)) return

    contains
        logical function ucheck(s)
            character(*), intent(in) :: s
            real(wp) :: formatted_read_out
            real(wp) :: to_num_out
            real(wp) :: abs_err
            real(wp) :: rel_err

            ucheck = .true.
            read(s,*) formatted_read_out
            to_num_out = to_num(s, to_num_out)
            abs_err = to_num_out - formatted_read_out
            rel_err = abs_err / formatted_read_out

            if(abs(rel_err) > 0.0_wp) then
                write(*,"('formatted read : ', g0)") formatted_read_out
                write(*,"('to_num         : ', g0)") to_num_out
                write(*,"('difference abs : ', g0)") abs_err
                write(*,"('difference rel : ', g0, '%')") rel_err * 100
                ucheck = .false.
            end if
        end function
    end subroutine

    subroutine test_to_dp(error)
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: wp = dp

        call check(error, ucheck("1.234"))
        if (allocated(error)) return

        call check(error, ucheck("1.E1"))
        if (allocated(error)) return

        call check(error, ucheck("1e0"))
        if (allocated(error)) return

        call check(error, ucheck("0.1234E0"))
        if (allocated(error)) return

        call check(error, ucheck("12.34E0"))
        if (allocated(error)) return

        call check(error, ucheck("0.34E2"))
        if (allocated(error)) return

        call check(error, ucheck(".34e0"))
        if (allocated(error)) return

        call check(error, ucheck("34.E1"))
        if (allocated(error)) return

        call check(error, ucheck("-34.5E1"))
        if (allocated(error)) return

        call check(error, ucheck("0.0021E10"))
        if (allocated(error)) return

        call check(error, ucheck("12.21e-1"))
        if (allocated(error)) return

        call check(error, ucheck("12.21e+001 "))
        if (allocated(error)) return

        call check(error, ucheck("-1"))
        if (allocated(error)) return

        call check(error, ucheck("+1"))
        if (allocated(error)) return

        call check(error, ucheck("+1.234"))
        if (allocated(error)) return

        call check(error, ucheck(" -0.23317260678539647E-01 "))
        if (allocated(error)) return

        call check(error, ucheck(" 2.5647869e-003 "//char(13)//char(10)))
        if (allocated(error)) return

        call check(error, ucheck("1.-3"))
        if (allocated(error)) return

        call check(error, ucheck("Inf"))
        if (allocated(error)) return

        call check(error, ucheck("-Inf"))
        if (allocated(error)) return

        call check(error, ucheck("NaN"))
        if (allocated(error)) return

        call check(error, ucheck("0.123456789123456789123456789123456789"))
        if (allocated(error)) return

        call check(error, ucheck("1234567890123456789012345678901234567890-9") )
        if (allocated(error)) return

        call check(error, ucheck("123456.78901234567890123456789012345678901234567890+2") )
        if (allocated(error)) return

        call check(error, ucheck("0.140129846432481707092372958328991613128026194187651577"//&
        &                        "175706828388979108268586060148663818836212158203125E-44"))
        if (allocated(error)) return

        call check(error, ucheck("5.405355598523852356954817904851589E-0002"))
        if (allocated(error)) return

        call check(error, ucheck("12345678901234567890.5e-10"))
        if (allocated(error)) return

        call check(error, ucheck("1234567890123456789012345678901234567890.5e-30"))
        if (allocated(error)) return

        call check(error, ucheck("0.000000000000000001234567"))
        if (allocated(error)) return

        call check(error, ucheck("000000000000000000001.5"))
        if (allocated(error)) return

        call check(error, ucheck("0.99999999999999999999"))
        if (allocated(error)) return

        call check(error, ucheck("9999999999999999999"))
        if (allocated(error)) return

        call check(error, ucheck("1e-310"))
        if (allocated(error)) return

        call check(error, ucheck("3.456789012345678e-308"))
        if (allocated(error)) return

    contains
        logical function ucheck(s)
            character(*), intent(in) :: s
            real(wp) :: formatted_read_out
            real(wp) :: to_num_out
            real(wp) :: abs_err
            real(wp) :: rel_err

            ucheck = .true.
            read(s,*) formatted_read_out
            to_num_out = to_num(s, to_num_out)
            abs_err = to_num_out - formatted_read_out
            rel_err = abs_err / formatted_read_out

            if(abs(rel_err) > 10*epsilon(0.0_wp)) then
                write(*,"('formatted read : ', g0)") formatted_read_out
                write(*,"('to_num         : ', g0)") to_num_out
                write(*,"('difference abs : ', g0)") abs_err
                write(*,"('difference rel : ', g0, '%')") rel_err * 100
                ucheck = .false.
            end if
        end function
    end subroutine


    subroutine test_to_int8(error)
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: wp = int8
        character(len=64) :: s

        call check(error, ucheck("0"))
        if (allocated(error)) return

        call check(error, ucheck("-0"))
        if (allocated(error)) return

        call check(error, ucheck("123"))
        if (allocated(error)) return

        call check(error, ucheck("-123"))
        if (allocated(error)) return

        call check(error, ucheck("+1"))
        if (allocated(error)) return

        call check(error, ucheck("+42"))
        if (allocated(error)) return

        call check(error, ucheck("   +99"))
        if (allocated(error)) return

        call check(error, ucheck("+0005"))
        if (allocated(error)) return

        call check(error, ucheck("   99"))
        if (allocated(error)) return

        call check(error, ucheck("0005"))
        if (allocated(error)) return

        call check(error, ucheck("-0008"))
        if (allocated(error)) return

        call check(error, ucheck("78  "))
        if (allocated(error)) return

        call check(error, ucheck("   -42   "))
        if (allocated(error)) return

        write(s,'(i0)') huge(0_wp)
        call check(error, ucheck(trim(s)))
        if (allocated(error)) return

        write(s,'(i0)') -huge(0_wp)-1
        call check(error, ucheck(trim(s)))
        if (allocated(error)) return

    contains
        logical function ucheck(s)
            character(*), intent(in) :: s
            integer(int8) :: formatted_read_out
            integer(int8) :: to_num_out

            ucheck = .true.
            read(s,*) formatted_read_out
            to_num_out = to_num(s, to_num_out)
            if(to_num_out /= formatted_read_out) then
                write(*,"('formatted read : ', i0)") formatted_read_out
                write(*,"('to_num         : ', i0)") to_num_out
                ucheck = .false.
            end if
        end function
    end subroutine
    subroutine test_to_int16(error)
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: wp = int16
        character(len=64) :: s

        call check(error, ucheck("0"))
        if (allocated(error)) return

        call check(error, ucheck("-0"))
        if (allocated(error)) return

        call check(error, ucheck("123"))
        if (allocated(error)) return

        call check(error, ucheck("-123"))
        if (allocated(error)) return

        call check(error, ucheck("+1"))
        if (allocated(error)) return

        call check(error, ucheck("+42"))
        if (allocated(error)) return

        call check(error, ucheck("   +99"))
        if (allocated(error)) return

        call check(error, ucheck("+0005"))
        if (allocated(error)) return

        call check(error, ucheck("   99"))
        if (allocated(error)) return

        call check(error, ucheck("0005"))
        if (allocated(error)) return

        call check(error, ucheck("-0008"))
        if (allocated(error)) return

        call check(error, ucheck("78  "))
        if (allocated(error)) return

        call check(error, ucheck("   -42   "))
        if (allocated(error)) return

        write(s,'(i0)') huge(0_wp)
        call check(error, ucheck(trim(s)))
        if (allocated(error)) return

        write(s,'(i0)') -huge(0_wp)-1
        call check(error, ucheck(trim(s)))
        if (allocated(error)) return

    contains
        logical function ucheck(s)
            character(*), intent(in) :: s
            integer(int16) :: formatted_read_out
            integer(int16) :: to_num_out

            ucheck = .true.
            read(s,*) formatted_read_out
            to_num_out = to_num(s, to_num_out)
            if(to_num_out /= formatted_read_out) then
                write(*,"('formatted read : ', i0)") formatted_read_out
                write(*,"('to_num         : ', i0)") to_num_out
                ucheck = .false.
            end if
        end function
    end subroutine
    subroutine test_to_int32(error)
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: wp = int32
        character(len=64) :: s

        call check(error, ucheck("0"))
        if (allocated(error)) return

        call check(error, ucheck("-0"))
        if (allocated(error)) return

        call check(error, ucheck("123"))
        if (allocated(error)) return

        call check(error, ucheck("-123"))
        if (allocated(error)) return

        call check(error, ucheck("+1"))
        if (allocated(error)) return

        call check(error, ucheck("+42"))
        if (allocated(error)) return

        call check(error, ucheck("   +99"))
        if (allocated(error)) return

        call check(error, ucheck("+0005"))
        if (allocated(error)) return

        call check(error, ucheck("   99"))
        if (allocated(error)) return

        call check(error, ucheck("0005"))
        if (allocated(error)) return

        call check(error, ucheck("-0008"))
        if (allocated(error)) return

        call check(error, ucheck("78  "))
        if (allocated(error)) return

        call check(error, ucheck("   -42   "))
        if (allocated(error)) return

        write(s,'(i0)') huge(0_wp)
        call check(error, ucheck(trim(s)))
        if (allocated(error)) return

        write(s,'(i0)') -huge(0_wp)-1
        call check(error, ucheck(trim(s)))
        if (allocated(error)) return

    contains
        logical function ucheck(s)
            character(*), intent(in) :: s
            integer(int32) :: formatted_read_out
            integer(int32) :: to_num_out

            ucheck = .true.
            read(s,*) formatted_read_out
            to_num_out = to_num(s, to_num_out)
            if(to_num_out /= formatted_read_out) then
                write(*,"('formatted read : ', i0)") formatted_read_out
                write(*,"('to_num         : ', i0)") to_num_out
                ucheck = .false.
            end if
        end function
    end subroutine
    subroutine test_to_int64(error)
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: wp = int64
        character(len=64) :: s

        call check(error, ucheck("0"))
        if (allocated(error)) return

        call check(error, ucheck("-0"))
        if (allocated(error)) return

        call check(error, ucheck("123"))
        if (allocated(error)) return

        call check(error, ucheck("-123"))
        if (allocated(error)) return

        call check(error, ucheck("+1"))
        if (allocated(error)) return

        call check(error, ucheck("+42"))
        if (allocated(error)) return

        call check(error, ucheck("   +99"))
        if (allocated(error)) return

        call check(error, ucheck("+0005"))
        if (allocated(error)) return

        call check(error, ucheck("   99"))
        if (allocated(error)) return

        call check(error, ucheck("0005"))
        if (allocated(error)) return

        call check(error, ucheck("-0008"))
        if (allocated(error)) return

        call check(error, ucheck("78  "))
        if (allocated(error)) return

        call check(error, ucheck("   -42   "))
        if (allocated(error)) return

        write(s,'(i0)') huge(0_wp)
        call check(error, ucheck(trim(s)))
        if (allocated(error)) return

        write(s,'(i0)') -huge(0_wp)-1
        call check(error, ucheck(trim(s)))
        if (allocated(error)) return

    contains
        logical function ucheck(s)
            character(*), intent(in) :: s
            integer(int64) :: formatted_read_out
            integer(int64) :: to_num_out

            ucheck = .true.
            read(s,*) formatted_read_out
            to_num_out = to_num(s, to_num_out)
            if(to_num_out /= formatted_read_out) then
                write(*,"('formatted read : ', i0)") formatted_read_out
                write(*,"('to_num         : ', i0)") to_num_out
                ucheck = .false.
            end if
        end function
    end subroutine

    subroutine test_to_num_base(error)
        type(error_type), allocatable, intent(out) :: error
        integer(int32) :: value
        integer(int8) :: position, status

        call to_num_base(" 123 rest", value, position, status)
        call check(error, value == 123_int32)
        if (allocated(error)) return
        call check(error, position == 5_int8)
        if (allocated(error)) return
        call check(error, status == 0_int8)
        if (allocated(error)) return

        call to_num_base("2147483648", value, position, status)
        call check(error, status /= 0_int8)
    end subroutine

    subroutine test_to_num_from_stream(error)
        type(error_type), allocatable, intent(out) :: error
        character(len=200), target :: buffer !! longer than huge(0_int8)
        character(len=:), pointer :: stream
        real(dp) :: value

        buffer = "0.12345678901234567 -25.0E-1"
        stream => buffer
        value = to_num_from_stream(stream, value)
        call check(error, abs(value - 0.12345678901234567_dp) <= epsilon(value))
        if (allocated(error)) return
        value = to_num_from_stream(stream, value)
        call check(error, abs(value + 2.5_dp) <= 4*epsilon(value))
    end subroutine

end module test_string_to_number

program tester
    use, intrinsic :: iso_fortran_env, only : error_unit
    use testdrive, only : run_testsuite, new_testsuite, testsuite_type
    use test_string_to_number, only : collect_string_to_number
    implicit none
    integer :: stat, is
    type(testsuite_type), allocatable :: testsuites(:)
    character(len=*), parameter :: fmt = '("#", *(1x, a))'

    stat = 0

    testsuites = [ &
        new_testsuite("string_to_number", collect_string_to_number) &
        ]

    do is = 1, size(testsuites)
        write(error_unit, fmt) "Testing:", testsuites(is)%name
        call run_testsuite(testsuites(is)%collect, error_unit, stat)
    end do

    if (stat > 0) then
        write(error_unit, '(i0, 1x, a)') stat, "test(s) failed!"
        error stop
    end if
end program
