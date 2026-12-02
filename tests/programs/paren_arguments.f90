module m
    implicit none
contains
    subroutine lag(n, xx, xgood, yy, ygood)
        integer, intent(in) :: n
        real, intent(in) :: xx(:)
        logical, intent(in) :: xgood(:)
        real, intent(out) :: yy(:)
        logical, intent(out) :: ygood(:)
        integer :: i
        do i = 1, size(xx)
            if (i > n) then
                yy(i) = xx(i - n)
                ygood(i) = xgood(i - n)
            else
                yy(i) = 0
                ygood(i) = .false.
            end if
        end do
    end subroutine lag
    subroutine twice(a, b)
        integer, intent(in) :: a
        integer, intent(out) :: b
        b = 2 * a
    end subroutine twice
end module m

program t13
    use m
    implicit none
    real :: x(4) = [1., 2., 3., 4.]
    logical :: g(4) = .true.
    integer :: k = 5
    character(len=4) :: s = 'ab'
    call lag(1, (x), (g), x, g)
    print *, x, g
    call twice((k), k)
    print *, k, (k) + 1, len((s)), (s) // 'z'
end program t13
