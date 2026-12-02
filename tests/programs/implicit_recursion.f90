module m
    implicit none
    type :: q
        integer :: v = 0
    end type q
    interface display
        module procedure display_q
    end interface
contains
    function vol(x) result(r)
        type(q), intent(in) :: x
        real :: r
        logical, parameter :: debug = .false.
        r = x%v * 0.5
        if (debug) call display(x)
    end function vol
    subroutine display_q(x)
        type(q), intent(in) :: x
        print *, x%v, vol(x)
    end subroutine display_q
    integer function fact(n)
        integer, intent(in) :: n
        if (n <= 1) then
            fact = 1
        else
            fact = n * fact2(n - 1)
        end if
    end function fact
    integer function fact2(n)
        integer, intent(in) :: n
        fact2 = fact(n)
    end function fact2
end module m

program t34
    use m
    implicit none
    call display(q(3))
    print *, fact(6)
end program t34
