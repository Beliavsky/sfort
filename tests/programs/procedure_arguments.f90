module funcs
    implicit none
    abstract interface
        real function real_fn(x)
            real, intent(in) :: x
        end function real_fn
        subroutine visitor(i, total)
            integer, intent(in) :: i
            integer, intent(inout) :: total
        end subroutine visitor
    end interface
contains
    real function square(x)
        real, intent(in) :: x
        square = x * x
    end function square
    real function cube(x)
        real, intent(in) :: x
        cube = x ** 3
    end function cube
    real function integrate(f, a, b, n)
        procedure(real_fn) :: f
        real, intent(in) :: a, b
        integer, intent(in) :: n
        integer :: i
        real :: h
        h = (b - a) / n
        integrate = 0.5 * (f(a) + f(b))
        do i = 1, n - 1
            integrate = integrate + f(a + i * h)
        end do
        integrate = integrate * h
    end function integrate
    real function bisect(g, lo, hi)
        interface
            real function g(x)
                real, intent(in) :: x
            end function g
        end interface
        real, intent(in) :: lo, hi
        real :: a, b, m
        integer :: k
        a = lo
        b = hi
        do k = 1, 40
            m = 0.5 * (a + b)
            if (g(a) * g(m) <= 0) then
                b = m
            else
                a = m
            end if
        end do
        bisect = m
    end function bisect
    real function shifted(x)
        real, intent(in) :: x
        shifted = x * x - 2
    end function shifted
    subroutine each(n, v, total)
        integer, intent(in) :: n
        procedure(visitor) :: v
        integer, intent(inout) :: total
        integer :: i
        do i = 1, n
            call v(i, total)
        end do
    end subroutine each
    subroutine add_sq(i, total)
        integer, intent(in) :: i
        integer, intent(inout) :: total
        total = total + i * i
    end subroutine add_sq
    real function twice(f, x)
        procedure(real_fn) :: f
        real, intent(in) :: x
        twice = integrate(f, 0.0, x, 10) * 2
    end function twice
end module funcs

program proc_args
    use funcs
    implicit none
    procedure(real_fn), pointer :: p => null()
    integer :: t
    print *, integrate(square, 0.0, 1.0, 100), integrate(cube, 0.0, 2.0, 100)
    print *, bisect(shifted, 0.0, 2.0)
    t = 0
    call each(4, add_sq, t)
    print *, t
    print *, associated(p)
    p => cube
    print *, associated(p), p(3.0), integrate(p, 0.0, 1.0, 10)
    p => square
    print *, p(3.0), twice(p, 1.0)
    nullify (p)
    print *, associated(p)
end program proc_args
