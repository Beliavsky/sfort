module m
    implicit none
    type :: t
        integer :: id = 5
        real :: x = 1.5
    end type t
contains
    subroutine show(v)
        type(t), intent(in) :: v
        print *, 'show', v%id, v%x
    end subroutine show
    subroutine change(v)
        type(t), intent(inout) :: v
        v%id = v%id * 10
    end subroutine change
end module m
program a
    use m
    implicit none
    type(t), allocatable :: x, y
    type(t) :: s
    print *, allocated(x)
    allocate (x)
    print *, allocated(x), x%id, x%x
    x%id = 7
    call show(x)
    call change(x)
    print *, x%id
    y = x
    y%id = 1
    print *, x%id, y%id
    deallocate (x)
    print *, allocated(x)
    x = t(3, 2.5)
    s = x
    print *, s%id, s%x
    allocate (y, stat=s%id)
    print *, s%id
    deallocate (y)
    allocate (y, source=t(8, 0.5))
    call show(y)
end program a
