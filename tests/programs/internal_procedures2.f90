module tools
    implicit none
contains
    integer function scale(n)
        integer, intent(in) :: n
        scale = 100 * n
    end function scale
end module tools

program more_internal
    use tools
    implicit none
    type :: point
        real :: x = 0, y = 0
    end type point
    type(point) :: p, q
    real :: v(5)
    integer :: k
    p = point(1.0, 2.0)
    q = shifted(p, 3.0)
    print *, q
    call move(p, dy=10.0)
    print *, p
    call move(p, 1.0)
    print *, p
    v = [1.0, 2.0, 3.0, 4.0, 5.0]
    print *, clamp(v, 2.0, 4.0)
    print *, scale(3)
    k = 4
    print *, outer(k)
    print *, norm(q)
contains
    function shifted(a, d)
        type(point), intent(in) :: a
        real, intent(in) :: d
        type(point) :: shifted
        shifted = point(a%x + d, a%y + d)
    end function shifted

    subroutine move(a, dx, dy)
        type(point), intent(inout) :: a
        real, intent(in), optional :: dx, dy
        if (present(dx)) a%x = a%x + dx
        if (present(dy)) a%y = a%y + dy
    end subroutine move

    elemental real function clamp(x, lo, hi)
        real, intent(in) :: x, lo, hi
        clamp = min(max(x, lo), hi)
    end function clamp

    integer function outer(n)
        integer, intent(in) :: n
        outer = inner(n) + k
    end function outer

    integer function inner(n)
        integer, intent(in) :: n
        inner = n * scale(n)
    end function inner

    real function norm(a)
        type(point), intent(in) :: a
        norm = sqrt(a%x**2 + a%y**2)
    end function norm
end program more_internal
