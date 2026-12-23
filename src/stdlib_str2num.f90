!> The `stdlib_str2num` module provides procedures and interfaces for converting
!> character data to numerical types. Currently supported: `integer` and `real`.
!> (Specification: :doc:`/specs/stdlib_str2num`)
!>
!> This code was adapted from
!> https://github.com/jalvesz/Fortran-String-to-Num and related design discussion
!> at https://fortran-lang.discourse.group/t/faster-string-to-double/.

module stdlib_str2num
    use stdlib_kinds, only: sp, dp, xdp, qp, int8, int16, int32, int64
    use, intrinsic:: ieee_arithmetic, only: ieee_value, ieee_positive_inf, ieee_quiet_nan
    implicit none
    private
    public :: to_num, to_num_from_stream, to_num_base
    
    integer(int8), parameter :: digit_0    = ichar('0',int8)
    integer(int8), parameter :: period     = ichar('.',int8) - digit_0
    integer(int8), parameter :: comma      = ichar(',',int8) - digit_0
    integer(int8), parameter :: minus_sign = ichar('-',int8) - digit_0
    integer(int8), parameter :: plus_sign  = ichar('+',int8) - digit_0
    integer(int8), parameter :: Inf        = ichar('I',int8) 
    integer(int8), parameter :: NaN        = ichar('N',int8) 
    integer(int8), parameter :: le         = ichar('e',int8) - digit_0
    integer(int8), parameter :: BE         = ichar('E',int8) - digit_0
    integer(int8), parameter :: ld         = ichar('d',int8) - digit_0
    integer(int8), parameter :: BD         = ichar('D',int8) - digit_0
    integer(int8), parameter :: LF = 10, CR = 13, WS = 32

    interface to_num
        !! version: experimental
        !!
        !! Conversion of strings to numbers
        !! (Specification: :doc:`/specs/stdlib_str2num`) 
        module procedure to_int8
        module procedure to_int16
        module procedure to_int32
        module procedure to_int64
        module procedure to_sp
        module procedure to_dp
    end interface

    interface to_num_from_stream
        !! version: experimental
        !!
        !! Conversion of a stream of values in a string to numbers
        !! (Specification: :doc:`/specs/stdlib_str2num`) 
        module procedure to_int8_from_stream
        module procedure to_int16_from_stream
        module procedure to_int32_from_stream
        module procedure to_int64_from_stream
        module procedure to_sp_from_stream
        module procedure to_dp_from_stream
    end interface

    interface to_num_base
        module procedure to_int8_base
        module procedure to_int16_base
        module procedure to_int32_base
        module procedure to_int64_base
        module procedure to_sp_base
        module procedure to_dp_base
    end interface
    
    contains
    
    !---------------------------------------------
    ! String To Number interfaces
    !---------------------------------------------

    elemental function to_int8(s,mold) result(v)
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        integer(int8), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        integer(int8) :: v !! Output integer(int8) value
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8)  :: stat !! error status
        !----------------------------------------------
        call to_num_base(s,v,p,stat)
    end function
    
    function to_int8_from_stream(s,mold,stat) result(v)
        ! -- In/out Variables
        character(len=:), pointer :: s !! input string
        integer(int8), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        integer(int8) :: v !! Output integer(int8) value
        integer(int8),intent(inout), optional :: stat
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8) :: err
        !----------------------------------------------
        call to_num_base(s,v,p,err)
        ! Promote p: mixing int8 with len() is a GNU extension, and len(s, kind=int8) overflows.
        p = min( int(p), len(s) )
        s => s(p:)
        if(present(stat)) stat = err
    end function

    elemental function to_int16(s,mold) result(v)
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        integer(int16), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        integer(int16) :: v !! Output integer(int16) value
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8)  :: stat !! error status
        !----------------------------------------------
        call to_num_base(s,v,p,stat)
    end function
    
    function to_int16_from_stream(s,mold,stat) result(v)
        ! -- In/out Variables
        character(len=:), pointer :: s !! input string
        integer(int16), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        integer(int16) :: v !! Output integer(int16) value
        integer(int8),intent(inout), optional :: stat
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8) :: err
        !----------------------------------------------
        call to_num_base(s,v,p,err)
        ! Promote p: mixing int8 with len() is a GNU extension, and len(s, kind=int8) overflows.
        p = min( int(p), len(s) )
        s => s(p:)
        if(present(stat)) stat = err
    end function

    elemental function to_int32(s,mold) result(v)
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        integer(int32), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        integer(int32) :: v !! Output integer(int32) value
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8)  :: stat !! error status
        !----------------------------------------------
        call to_num_base(s,v,p,stat)
    end function
    
    function to_int32_from_stream(s,mold,stat) result(v)
        ! -- In/out Variables
        character(len=:), pointer :: s !! input string
        integer(int32), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        integer(int32) :: v !! Output integer(int32) value
        integer(int8),intent(inout), optional :: stat
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8) :: err
        !----------------------------------------------
        call to_num_base(s,v,p,err)
        ! Promote p: mixing int8 with len() is a GNU extension, and len(s, kind=int8) overflows.
        p = min( int(p), len(s) )
        s => s(p:)
        if(present(stat)) stat = err
    end function

    elemental function to_int64(s,mold) result(v)
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        integer(int64), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        integer(int64) :: v !! Output integer(int64) value
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8)  :: stat !! error status
        !----------------------------------------------
        call to_num_base(s,v,p,stat)
    end function
    
    function to_int64_from_stream(s,mold,stat) result(v)
        ! -- In/out Variables
        character(len=:), pointer :: s !! input string
        integer(int64), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        integer(int64) :: v !! Output integer(int64) value
        integer(int8),intent(inout), optional :: stat
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8) :: err
        !----------------------------------------------
        call to_num_base(s,v,p,err)
        ! Promote p: mixing int8 with len() is a GNU extension, and len(s, kind=int8) overflows.
        p = min( int(p), len(s) )
        s => s(p:)
        if(present(stat)) stat = err
    end function

    elemental function to_sp(s,mold) result(v)
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        real(sp), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        real(sp) :: v !! Output real(sp) value
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8)  :: stat !! error status
        !----------------------------------------------
        call to_num_base(s,v,p,stat)
    end function
    
    function to_sp_from_stream(s,mold,stat) result(v)
        ! -- In/out Variables
        character(len=:), pointer :: s !! input string
        real(sp), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        real(sp) :: v !! Output real(sp) value
        integer(int8),intent(inout), optional :: stat
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8) :: err
        !----------------------------------------------
        call to_num_base(s,v,p,err)
        ! Promote p: mixing int8 with len() is a GNU extension, and len(s, kind=int8) overflows.
        p = min( int(p), len(s) )
        s => s(p:)
        if(present(stat)) stat = err
    end function

    elemental function to_dp(s,mold) result(v)
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        real(dp), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        real(dp) :: v !! Output real(dp) value
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8)  :: stat !! error status
        !----------------------------------------------
        call to_num_base(s,v,p,stat)
    end function
    
    function to_dp_from_stream(s,mold,stat) result(v)
        ! -- In/out Variables
        character(len=:), pointer :: s !! input string
        real(dp), intent(in) :: mold !! dummy argument to disambiguate at compile time the generic interface
        real(dp) :: v !! Output real(dp) value
        integer(int8),intent(inout), optional :: stat
        ! -- Internal Variables
        integer(int8) :: p !! position within the number
        integer(int8) :: err
        !----------------------------------------------
        call to_num_base(s,v,p,err)
        ! Promote p: mixing int8 with len() is a GNU extension, and len(s, kind=int8) overflows.
        p = min( int(p), len(s) )
        s => s(p:)
        if(present(stat)) stat = err
    end function

    !---------------------------------------------
    ! String To Number Implementations
    !---------------------------------------------

    elemental subroutine to_int8_base(s,v,p,stat)
        !! Return an int8 integer
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        integer(int8), intent(out)  :: v !! Output real value
        integer(int8), intent(out)  :: p !! position within the number
        integer(int8), intent(out)  :: stat !! status upon succes or failure to read
        ! -- Internal Variables
        integer(int8)  :: val
        integer(int8) :: sign
        !----------------------------------------------
        stat = 23 !! initialize error status with any number > 0
        !----------------------------------------------
        ! Find first non white space
        p = shift_to_nonwhitespace(s)
        !----------------------------------------------
        ! Verify leading sign
        sign = 1
        if(p<=len(s)) then
            if(iachar(s(p:p)) == minus_sign+digit_0 ) then
                sign = -1
                p = p + 1
            else if(iachar(s(p:p)) == plus_sign+digit_0 ) then
                p = p + 1
            end if
        else
            return
        end if
        !----------------------------------------------
        v = 0
        do while( p<=len(s) )
            val = iachar(s(p:p))-digit_0
            if( val >= 0 .and. val <= 9 ) then
                v = v*10 + val
                p = p + 1
            else
                exit
            end if
        end do
        if(v >= 0) then
            v = sign * v
            stat = 0
        else
            stat = -1 !! Indicates integer overflow
        end if
    end subroutine
    elemental subroutine to_int16_base(s,v,p,stat)
        !! Return an int16 integer
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        integer(int16), intent(out)  :: v !! Output real value
        integer(int8), intent(out)  :: p !! position within the number
        integer(int8), intent(out)  :: stat !! status upon succes or failure to read
        ! -- Internal Variables
        integer(int8)  :: val
        integer(int8) :: sign
        !----------------------------------------------
        stat = 23 !! initialize error status with any number > 0
        !----------------------------------------------
        ! Find first non white space
        p = shift_to_nonwhitespace(s)
        !----------------------------------------------
        ! Verify leading sign
        sign = 1
        if(p<=len(s)) then
            if(iachar(s(p:p)) == minus_sign+digit_0 ) then
                sign = -1
                p = p + 1
            else if(iachar(s(p:p)) == plus_sign+digit_0 ) then
                p = p + 1
            end if
        else
            return
        end if
        !----------------------------------------------
        v = 0
        do while( p<=len(s) )
            val = iachar(s(p:p))-digit_0
            if( val >= 0 .and. val <= 9 ) then
                v = v*10 + val
                p = p + 1
            else
                exit
            end if
        end do
        if(v >= 0) then
            v = sign * v
            stat = 0
        else
            stat = -1 !! Indicates integer overflow
        end if
    end subroutine
    elemental subroutine to_int32_base(s,v,p,stat)
        !! Return an int32 integer
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        integer(int32), intent(out)  :: v !! Output real value
        integer(int8), intent(out)  :: p !! position within the number
        integer(int8), intent(out)  :: stat !! status upon succes or failure to read
        ! -- Internal Variables
        integer(int8)  :: val
        integer(int8) :: sign
        !----------------------------------------------
        stat = 23 !! initialize error status with any number > 0
        !----------------------------------------------
        ! Find first non white space
        p = shift_to_nonwhitespace(s)
        !----------------------------------------------
        ! Verify leading sign
        sign = 1
        if(p<=len(s)) then
            if(iachar(s(p:p)) == minus_sign+digit_0 ) then
                sign = -1
                p = p + 1
            else if(iachar(s(p:p)) == plus_sign+digit_0 ) then
                p = p + 1
            end if
        else
            return
        end if
        !----------------------------------------------
        v = 0
        do while( p<=len(s) )
            val = iachar(s(p:p))-digit_0
            if( val >= 0 .and. val <= 9 ) then
                v = v*10 + val
                p = p + 1
            else
                exit
            end if
        end do
        if(v >= 0) then
            v = sign * v
            stat = 0
        else
            stat = -1 !! Indicates integer overflow
        end if
    end subroutine
    elemental subroutine to_int64_base(s,v,p,stat)
        !! Return an int64 integer
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        integer(int64), intent(out)  :: v !! Output real value
        integer(int8), intent(out)  :: p !! position within the number
        integer(int8), intent(out)  :: stat !! status upon succes or failure to read
        ! -- Internal Variables
        integer(int8)  :: val
        integer(int8) :: sign
        !----------------------------------------------
        stat = 23 !! initialize error status with any number > 0
        !----------------------------------------------
        ! Find first non white space
        p = shift_to_nonwhitespace(s)
        !----------------------------------------------
        ! Verify leading sign
        sign = 1
        if(p<=len(s)) then
            if(iachar(s(p:p)) == minus_sign+digit_0 ) then
                sign = -1
                p = p + 1
            else if(iachar(s(p:p)) == plus_sign+digit_0 ) then
                p = p + 1
            end if
        else
            return
        end if
        !----------------------------------------------
        v = 0
        do while( p<=len(s) )
            val = iachar(s(p:p))-digit_0
            if( val >= 0 .and. val <= 9 ) then
                v = v*10 + val
                p = p + 1
            else
                exit
            end if
        end do
        if(v >= 0) then
            v = sign * v
            stat = 0
        else
            stat = -1 !! Indicates integer overflow
        end if
    end subroutine

    elemental subroutine to_sp_base(s,v,p,stat)
        integer, parameter :: wp    = sp
        !! Sequentially unroll the character and get the sub integers composing the whole number, fraction and exponent
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        real(wp), intent(inout)  :: v !! Output real value
        integer(int8), intent(out)  :: p !! last position within the string
        integer(int8), intent(out)  :: stat !! status upon success or failure to read

        ! -- Internal Variables
        integer(int8), parameter :: nwnb = 39 !! number of whole number factors
        integer(int8), parameter :: nfnb = 37 !! number of fractional number factors
        integer :: e
        ! Notice: We use dp here to obtain exact precision for sp.
        ! Otherwise errors may appear in comparison to formatted read.
        ! See https://github.com/fortran-lang/stdlib/pull/743#issuecomment-1791953430 for more details
        real(dp), parameter :: whole_number_base(nwnb)   = [(10._dp**(nwnb-e),e=1,nwnb)]
        real(dp), parameter :: fractional_base(nfnb)   = [(10._dp**(-e),e=1,nfnb)]
        real(dp), parameter :: expbase(nwnb+nfnb) = [whole_number_base, fractional_base]

        integer(int8)  :: sign, sige !! sign of integer number and exponential
        integer, parameter :: maxdpt = 11 !! Maximum depth to read values on int_wp
        integer(dp) :: int_wp !! long integer to capture fractional part
        integer     :: i_exp !! integer to capture whole number part
        integer     :: exp_aux
        integer(int8)  :: i, pP, pE, val , resp, ndigits
        !----------------------------------------------
        stat = 23 !! initialize error status with any number > 0
        !----------------------------------------------
        ! Find first non white space
        p = shift_to_nonwhitespace(s)
        !----------------------------------------------
        ! Verify leading sign
        sign = 1
        if( iachar(s(p:p)) == minus_sign+digit_0 ) then
            sign = -1
            p = p + 1
        else if( iachar(s(p:p)) == plus_sign+digit_0 ) then
            p = p + 1
        end if
        if( iachar(s(p:p)) == Inf ) then
            v = sign*ieee_value(v,  ieee_positive_inf)
            return
        else if( iachar(s(p:p)) == NaN ) then
            v = ieee_value(v,  ieee_quiet_nan)
            return
        end if
        !----------------------------------------------
        ! read whole and fractional number in a single integer
        pP = 127
        int_wp = 0
        ndigits = 0
        i = p
        do while( i<=len(s) )
            val = iachar(s(i:i))-digit_0
            if( val >= 0 .and. val <= 9 ) then
                if( ndigits == maxdpt-1 ) exit
                int_wp = int_wp*10 + val
                if( int_wp /= 0 ) ndigits = ndigits + 1 ! leading zeros are not counted
            else if( val == period .and. pP == 127 ) then
                pP = i
            else
                exit
            end if
            i = i + 1
        end do
        pE = i ! Fix the exponent position
        do while( i<=len(s) )
           val = iachar(s(i:i))-digit_0
           if( val == period .and. pP == 127 ) then
              pP = i ! the decimal point can come after the digits read above
           else if( val < 0 .or. val > 9 ) then
              exit
           end if
           i = i + 1
        end do
        p = i
        resp = pE-min(pP,p) ! If no decimal indicator found it is taken as being in the current p position
        if( resp <= 0 ) resp = resp+1 
        !----------------------------------------------
        ! Get exponential
        sige = 1
        if( p<len(s) ) then
            if( any([le,BE,ld,BD]+digit_0==iachar(s(p:p))) ) p = p + 1
            if( iachar(s(p:p)) == minus_sign+digit_0 ) then
                sige = -1
                p = p + 1
            else if( iachar(s(p:p)) == plus_sign+digit_0 ) then
                p = p + 1
            end if
        end if
        
        i_exp = 0
        do while( p<=len(s) )
            val = iachar(s(p:p))-digit_0
            if( val >= 0 .and. val <= 9 ) then
                i_exp = i_exp*10_int8 + val
                p = p + 1
            else
                exit
            end if
        end do
        
        exp_aux = nwnb-1+resp-sige*i_exp
        if( exp_aux>0 .and. exp_aux<=nwnb+nfnb ) then
            v = sign*int_wp*expbase(exp_aux)
        else
            v = sign*int_wp*10._dp**(sige*i_exp-resp+1)
        end if
        stat = 0
    end subroutine

    elemental subroutine to_dp_base(s,v,p,stat)
        integer, parameter :: wp    = dp
        !! Sequentially unroll the character and get the sub integers composing the whole number, fraction and exponent
        ! -- In/out Variables
        character(*), intent(in) :: s !! input string
        real(wp), intent(inout)  :: v !! Output real value
        integer(int8), intent(out)  :: p !! last position within the string
        integer(int8), intent(out)  :: stat !! status upon success or failure to read

        ! -- Internal Variables
        integer(int8), parameter :: nwnb = 40 !! number of whole number factors
        integer(int8), parameter :: nfnb = 64 !! number of fractional number factors
        integer :: e
        real(wp), parameter :: whole_number_base(nwnb)   = [(10._wp**(nwnb-e),e=1,nwnb)]
        real(wp), parameter :: fractional_base(nfnb)   = [(10._wp**(-e),e=1,nfnb)]
        real(wp), parameter :: expbase(nwnb+nfnb) = [whole_number_base, fractional_base]

        integer(int8)  :: sign, sige !! sign of integer number and exponential
        integer, parameter :: maxdpt = 19 !! Maximum depth to read values on int_wp
        integer(wp) :: int_wp !! long integer to capture fractional part
        integer     :: i_exp !! integer to capture whole number part
        integer     :: exp_aux
        integer(int8)  :: i, pP, pE, val , resp, ndigits
        !----------------------------------------------
        stat = 23 !! initialize error status with any number > 0
        !----------------------------------------------
        ! Find first non white space
        p = shift_to_nonwhitespace(s)
        !----------------------------------------------
        ! Verify leading sign
        sign = 1
        if( iachar(s(p:p)) == minus_sign+digit_0 ) then
            sign = -1
            p = p + 1
        else if( iachar(s(p:p)) == plus_sign+digit_0 ) then
            p = p + 1
        end if
        if( iachar(s(p:p)) == Inf ) then
            v = sign*ieee_value(v,  ieee_positive_inf)
            return
        else if( iachar(s(p:p)) == NaN ) then
            v = ieee_value(v,  ieee_quiet_nan)
            return
        end if
        !----------------------------------------------
        ! read whole and fractional number in a single integer
        pP = 127
        int_wp = 0
        ndigits = 0
        i = p
        do while( i<=len(s) )
            val = iachar(s(i:i))-digit_0
            if( val >= 0 .and. val <= 9 ) then
                if( ndigits == maxdpt-1 ) exit
                int_wp = int_wp*10 + val
                if( int_wp /= 0 ) ndigits = ndigits + 1 ! leading zeros are not counted
            else if( val == period .and. pP == 127 ) then
                pP = i
            else
                exit
            end if
            i = i + 1
        end do
        pE = i ! Fix the exponent position
        do while( i<=len(s) )
           val = iachar(s(i:i))-digit_0
           if( val == period .and. pP == 127 ) then
              pP = i ! the decimal point can come after the digits read above
           else if( val < 0 .or. val > 9 ) then
              exit
           end if
           i = i + 1
        end do
        p = i
        resp = pE-min(pP,p) ! If no decimal indicator found it is taken as being in the current p position
        if( resp <= 0 ) resp = resp+1 
        !----------------------------------------------
        ! Get exponential
        sige = 1
        if( p<len(s) ) then
            if( any([le,BE,ld,BD]+digit_0==iachar(s(p:p))) ) p = p + 1
            if( iachar(s(p:p)) == minus_sign+digit_0 ) then
                sige = -1
                p = p + 1
            else if( iachar(s(p:p)) == plus_sign+digit_0 ) then
                p = p + 1
            end if
        end if
        
        i_exp = 0
        do while( p<=len(s) )
            val = iachar(s(p:p))-digit_0
            if( val >= 0 .and. val <= 9 ) then
                i_exp = i_exp*10_int8 + val
                p = p + 1
            else
                exit
            end if
        end do
        
        exp_aux = nwnb-1+resp-sige*i_exp
        if( exp_aux>0 .and. exp_aux<=nwnb+nfnb ) then
            v = sign*int_wp*expbase(exp_aux)
        else
            ! In two steps: 10**exp_aux alone can underflow when v does not
            exp_aux = sige*i_exp-resp+1
            v = sign*int_wp*10._wp**real(exp_aux/2,wp)*10._wp**real(exp_aux-exp_aux/2,wp)
        end if
        stat = 0
    end subroutine


    
    !---------------------------------------------
    ! Internal Utility functions
    !---------------------------------------------
    
    elemental function shift_to_nonwhitespace(s) result(p)
        !! move string to position of the next non white space character
        character(*),intent(in) :: s !! character chain
        integer(int8) :: p !! position
        !----------------------------------------------
        p = 1
        do while( p<len(s) .and. (iachar(s(p:p))==WS .or. iachar(s(p:p))==LF .or. iachar(s(p:p))==CR) ) 
            p = p + 1
        end do
    end function
    
    elemental function shift_to_whitespace(s) result(p)
        !! move string to position of the next white space character
        character(*),intent(in) :: s !! character chain
        integer(int8) :: p !! position
        !----------------------------------------------
        p = 1
        do while( p<len(s) .and. .not.(iachar(s(p:p))==WS .or. iachar(s(p:p))==LF .or. iachar(s(p:p))==CR) ) 
            p = p + 1
        end do
    end function
    
end module stdlib_str2num
