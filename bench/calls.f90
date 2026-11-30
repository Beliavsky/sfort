! 2,000,000 calls of a small pure function and an elemental function.
module funcs
    implicit none
contains
    pure real(8) function poly(x)
        real(8), intent(in) :: x
        poly = (2*x + 1)*x - 3
    end function poly

    elemental real(8) function half(x)
        real(8), intent(in) :: x
        half = 0.5d0 * x
    end function half
end module funcs

program calls
    use funcs
    implicit none
    integer :: i
    real(8) :: s, v(1000000)
    s = 0
    do i = 1, 1000000
        s = s + poly(1.0d-6 * i)
    end do
    v = 1
    v = half(v)
    print *, s, sum(v)
end program calls
