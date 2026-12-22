! gfortran's LOC(x): the distance between the LOCs of two elements is
! their distance in bytes, the LOC of an array is that of its first
! element, and a whole array passed to a dummy has the same LOC there, also
! written as a section of all its elements, x(:), as gfortran passes it.
program gnu_loc
    implicit none
    integer :: a(5), n
    real(8) :: x(3)
    complex :: z(2)
    logical :: l(4)
    integer(8) :: p
    p = loc(a)
    print *, loc(a(2)) - loc(a(1)), loc(a(5)) - p, loc(a) == loc(a(1))
    print *, loc(x(3)) - loc(x(1)), loc(z(2)) - loc(z(1)), loc(l(4)) - loc(l(2)), kind(loc(n))
    print *, loc(n) == loc(n), loc(n) /= loc(p)
    call s(a, p)
    call s(a(:), p)
    call e(a(:), 5, p)
contains
    subroutine e(b, n, q)
        integer, intent(in) :: n
        integer :: b(n)
        integer(8), intent(in) :: q
        print *, 'explicit', loc(b) == q
    end subroutine e
    subroutine s(b, q)
        integer :: b(:)
        integer(8), intent(in) :: q
        print *, 'same', loc(b) == q, loc(b(3)) - q
    end subroutine s
end program gnu_loc
