! VALUE arrays (Fortran 2008). gfortran rejects them ("VALUE attribute
! conflicts with DIMENSION attribute"), so value_arrays.out holds the
! expected output, whose values were checked against ifx 2025.0.
module m
    implicit none
    type :: pt
        integer :: x = 0
        real :: c(2) = 0
    end type pt
contains
    subroutine s(v, w, n)
        integer, value :: n
        integer, value :: v(:)
        real, value :: w(n)
        v = v + 1
        w(1) = -1
        print *, v, w, lbound(w), size(v)
    end subroutine s
    integer function total(v) result(t)
        integer, value :: v(:, :)
        v(1, :) = 0
        t = sum(v)
    end function total
    pure integer function first_pos(v) result(k)
        integer, value :: v(:)
        k = 0
        v = abs(v)
        if (size(v) > 0) k = maxloc(v, dim=1)
    end function first_pos
    subroutine opt(v)
        integer, value, optional :: v(:)
        if (present(v)) then
            v(1) = 99
            print *, 'present', v
        else
            print *, 'absent'
        end if
    end subroutine opt
    subroutine names(c)
        character(len=3), value :: c(2)
        c(2) = 'zzz'
        print *, c
    end subroutine names
    subroutine pts(p, q)
        type(pt), value :: p(:)
        type(pt), value :: q
        p%x = p%x * 10
        q%c(1) = 7
        print *, p%x, q%c
    end subroutine pts
    subroutine bounds(v)
        integer, value :: v(0:2)
        v(0) = -5
        print *, lbound(v), ubound(v), v
    end subroutine bounds
end module m

program va2
    use m
    implicit none
    integer :: a(3) = [1, 2, 3], b(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    real :: r(2) = [5., 6.]
    character(len=3) :: c(2) = ['abc', 'def']
    type(pt) :: p(2), q
    call s(a, r, 2)
    print *, a, r
    call s(a(3:1:-1), [8., 9.], 2)
    print *, total(b), b
    print *, first_pos([3, -7, 2]), first_pos(a)
    call opt(a)
    call opt()
    print *, a
    call names(c)
    print *, c
    p%x = [1, 2]
    call pts(p, q)
    print *, p%x, q%c
    call bounds(a)
    print *, a
end program va2
