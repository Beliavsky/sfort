! --specifics: references to generic procedures and operators written as
! references to their specific procedures, which are PRIVATE here, the
! generics reached by USE with ONLY and renames, a CALL, an operator, and a
! generic reached only through another module (which stays generic).
module halves
    implicit none
    private
    public :: half, operator(.twice.), show
    interface half
        module procedure half_real, half_int
    end interface half
    interface operator(.twice.)
        module procedure twice_int, twice_real
    end interface
    interface show
        module procedure show_int, show_real
    end interface show
contains
    real function half_real(x)
        real, intent(in) :: x
        half_real = x/2
    end function half_real
    integer function half_int(i)
        integer, intent(in) :: i
        half_int = i/2
    end function half_int
    integer function twice_int(i)
        integer, intent(in) :: i
        twice_int = 2*i
    end function twice_int
    real function twice_real(x)
        real, intent(in) :: x
        twice_real = 2*x
    end function twice_real
    subroutine show_int(i)
        integer, intent(in) :: i
        print '(a, i0)', 'int ', i
    end subroutine show_int
    subroutine show_real(x)
        real, intent(in) :: x
        print '(a, f0.2)', 'real ', x
    end subroutine show_real
end module halves

module passes
    use halves
    implicit none
contains
    integer function quarter(i)
        integer, intent(in) :: i
        quarter = half(half(i))
    end function quarter
end module passes

program specifics_option
    use halves, only: halve => half, operator(.twice.), show
    use passes, only: quarter
    implicit none
    print *, halve(5.0), halve(7), .twice. 4, .twice. 1.5
    print *, quarter(20), halve(.twice. 3)
    call show(3)
    call show(halve(3.0))
    call via_passes()
end program specifics_option

subroutine via_passes()
    use passes
    implicit none
    print *, half(9), quarter(9)
end subroutine via_passes
! SFORT-OPTIONS: --specifics
