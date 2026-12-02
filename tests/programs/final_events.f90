! The expected output is in final_events.out (from gfortran 17): gfortran 14 does not give an INTENT(OUT) dummy its default initial value.
module m
    implicit none
    type :: t
        integer :: id = 0
    contains
        final :: fin_t
    end type t
    type, extends(t) :: u
    contains
        final :: fin_u
    end type u
contains
    subroutine fin_t(x)
        type(t), intent(inout) :: x
        print *, 'fin_t', x%id
    end subroutine fin_t
    subroutine fin_u(x)
        type(u), intent(inout) :: x
        print *, 'fin_u', x%id
    end subroutine fin_u
    subroutine local()
        type(t) :: a
        a%id = 1
        print *, 'in local'
    end subroutine local
    subroutine local_alloc()
        type(t), allocatable :: a
        allocate (a)
        a%id = 2
    end subroutine local_alloc
    subroutine out(x)
        type(t), intent(out) :: x
        print *, 'in out', x%id
        x%id = 9
    end subroutine out
    subroutine poly_local()
        class(t), allocatable :: p
        allocate (u :: p)
        p%id = 3
    end subroutine poly_local
end module m
program p
    use m
    implicit none
    type(t) :: a, b
    class(t), allocatable :: c
    type(t), allocatable :: d
    print *, 'local'; call local()
    print *, 'local_alloc'; call local_alloc()
    print *, 'poly_local'; call poly_local()
    a%id = 4
    print *, 'out'; call out(a)
    b%id = 5
    print *, 'assign'; a = b
    print *, 'assign ctor'; a = t(6)
    allocate (u :: c)
    c%id = 7
    print *, 'dealloc poly'; deallocate (c)
    allocate (d)
    d%id = 8
    print *, 'dealloc'; deallocate (d)
    print *, 'end'
end program p
