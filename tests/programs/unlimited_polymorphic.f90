! The expected output is in unlimited_polymorphic.out (from gfortran 17): the program built by gfortran 14 or 15 crashes.
module any_mod
    implicit none
    type :: point
        real :: x = 0, y = 0
    end type point
    type :: box
        class(*), allocatable :: item
    end type box
contains
    subroutine describe(v)
        class(*), intent(in) :: v
        select type (v)
        type is (integer)
            print *, 'integer', v
        type is (real)
            print *, 'real', v
        type is (real(kind(1.0d0)))
            print *, 'double', v
        type is (character(*))
            print *, 'character [', v, ']'
        type is (logical)
            print *, 'logical', v
        type is (complex)
            print *, 'complex', v
        type is (point)
            print *, 'point', v%x, v%y
        class default
            print *, 'something else'
        end select
    end subroutine describe
    subroutine bump(v)
        class(*), intent(inout) :: v
        select type (v)
        type is (integer)
            v = v + 1
        type is (point)
            v%x = v%x + 1
        end select
    end subroutine bump
end module any_mod

program unlimited
    use any_mod
    implicit none
    class(*), allocatable :: a, b
    type(box) :: boxes(4)
    integer :: i, n
    type(point) :: p
    call describe(42)
    call describe(2.5)
    call describe(1.25d0)
    call describe('hello')
    call describe(.true.)
    call describe((1.0, -2.0))
    call describe(point(3.0, 4.0))
    n = 10
    call bump(n)
    p = point(1.0, 1.0)
    call bump(p)
    print *, n, p%x
    a = 7
    call describe(a)
    b = a
    a = 'text'
    call describe(a)
    call describe(b)
    print *, allocated(a)
    deallocate (a)
    print *, allocated(a)
    allocate (a, source=point(5.0, 6.0))
    call describe(a)
    deallocate (b)
    allocate (point :: b)
    call describe(b)
    boxes(1)%item = 1
    boxes(2)%item = 'two'
    boxes(3)%item = point(3.0, 3.0)
    do i = 1, 4
        if (allocated(boxes(i)%item)) then
            call describe(boxes(i)%item)
        else
            print *, 'empty box'
        end if
    end do
    select type (x => boxes(3)%item)
    type is (point)
        print *, 'box 3 x =', x%x
    end select
end program unlimited
