module numerics
    implicit none
contains
    real function simpson(f, a, b, n)
        real, external :: f
        real, intent(in) :: a, b
        integer, intent(in) :: n
        integer :: i
        real :: h
        h = (b - a) / n
        simpson = f(a) + f(b)
        do i = 1, n - 1
            simpson = simpson + merge(4.0, 2.0, mod(i, 2) == 1) * f(a + i * h)
        end do
        simpson = simpson * h / 3
    end function simpson
    subroutine for_each(n, visit, x)
        integer, intent(in) :: n
        external visit
        real, intent(inout) :: x(n)
        integer :: i
        do i = 1, n
            call visit(i, x(i))
        end do
    end subroutine for_each
    subroutine newton(fdf, x0, x)
        external fdf
        real, intent(in) :: x0
        real, intent(out) :: x
        real :: fx, dfx
        integer :: k
        x = x0
        do k = 1, 20
            call fdf(x, fx, dfx)
            x = x - fx / dfx
        end do
    end subroutine newton
    subroutine relay(g, n)
        external g
        integer, intent(in) :: n
        call for_both(g, n)
    end subroutine relay
    subroutine for_both(h, n)
        external h
        integer, intent(in) :: n
        call h(n)
        call h(n + 1)
    end subroutine for_both
    subroutine apply_vec(op, v)
        external op
        real, intent(inout) :: v(:)
        call op(v, size(v))
    end subroutine apply_vec
end module numerics

real function poly(x)
    implicit none
    real, intent(in) :: x
    poly = 3 * x * x
end function poly

subroutine square_it(i, x)
    implicit none
    integer, intent(in) :: i
    real, intent(inout) :: x
    x = x * x + i
end subroutine square_it

subroutine cubic(x, f, df)
    implicit none
    real, intent(in) :: x
    real, intent(out) :: f, df
    f = x**3 - 8
    df = 3 * x**2
end subroutine cubic

subroutine say(n)
    implicit none
    integer, intent(in) :: n
    print *, 'say', n
end subroutine say

subroutine scale_all(v, n)
    implicit none
    integer, intent(in) :: n
    real, intent(inout) :: v(n)
    v = 10 * v
end subroutine scale_all

program implicit_dummies
    use numerics
    implicit none
    real, external :: poly
    external square_it, cubic, say, scale_all
    real :: x(3) = [1.0, 2.0, 3.0], root, w(4) = 1.5
    print *, simpson(poly, 0.0, 1.0, 10), simpson(local_sin, 0.0, 3.14159265, 20)
    call for_each(3, square_it, x)
    print *, x
    call newton(cubic, 1.0, root)
    print *, root
    call relay(say, 5)
    call apply_vec(scale_all, w)
    print *, w
contains
    real function local_sin(t)
        real, intent(in) :: t
        local_sin = sin(t)
    end function local_sin
end program implicit_dummies
