! Backend: INTENT(OUT) for a dummy array every path gives a value whole
! before using it: a section of all of it, a DO loop over each extent
! assigning each element (nested for two dimensions), an IF construct with
! ELSE each of whose blocks does (x(1) where IF (n == 1)) or stops. Not where
! a loop misses an element, reads an earlier one, may EXIT, or an IF has no
! ELSE.
subroutine linspace(n, a, b, xl)
    integer :: n, i
    real :: a, b, xl(n)
    if (n == 1) then
        xl(1) = (a + b)/2
    else
        do i = 1, n
            xl(i) = (real(n - i)*a + real(i - 1)*b)/real(n - 1)
        end do
    end if
end subroutine linspace
subroutine fill2(m, n, a)
    integer :: m, n, i, j
    real :: a(m, n)
    do j = 1, n
        do i = 1, m
            a(i, j) = i + 10*j
        end do
    end do
end subroutine fill2
subroutine whole(n, f, g)
    integer :: n
    real :: f(n), g(n)
    f(1:n) = 1.0
    g(:) = 2.0
end subroutine whole
subroutine partial(n, xp)
    integer :: n, i
    real :: xp(n)
    do i = 2, n
        xp(i) = 0.0
    end do
end subroutine partial
subroutine reads(n, xr)
    integer :: n, i
    real :: xr(n)
    do i = 1, n
        xr(i) = 0.0
        if (i > 1) xr(i) = xr(i - 1) + 1
    end do
end subroutine reads
subroutine noelse(n, xn)
    integer :: n
    real :: xn(n)
    if (n > 0) then
        xn(1:n) = 3.0
    end if
end subroutine noelse
subroutine early(n, xe)
    integer :: n, i
    real :: xe(n)
    do i = 1, n
        if (i > 3) exit
        xe(i) = 1.0
    end do
end subroutine early
subroutine stops(n, xs)
    integer :: n
    real :: xs(n)
    if (n < 1) then
        stop 'bad n'
    else
        xs = 5.0
    end if
end subroutine stops
program p
    real :: x(4), a(2, 3), f(3), g(3), y(4)
    call linspace(4, 0.0, 12.0, x)
    print *, x
    call fill2(2, 3, a)
    print *, a
    call whole(3, f, g)
    print *, f, g
    y = 9.0
    call partial(4, y)
    print *, y
    call reads(4, y)
    print *, y
    call noelse(4, y)
    print *, y
    y = 7.0
    call early(4, y)
    print *, y
    call stops(4, y)
    print *, y
end program p
! EMIT-CONTAINS: real, intent(out) :: xl(n)
! EMIT-CONTAINS: real, intent(out) :: a(m, n)
! EMIT-CONTAINS: real, intent(out) :: f(n), g(n)
! EMIT-CONTAINS: real, intent(out) :: xs(n)
! EMIT-LACKS: intent(out) :: xp(n)
! EMIT-LACKS: intent(out) :: xr(n)
! EMIT-LACKS: intent(out) :: xn(n)
! EMIT-LACKS: intent(out) :: xe(n)
