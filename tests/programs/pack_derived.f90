module m
    implicit none
    type :: dt
        integer :: d = 0
    end type dt
contains
    subroutine set_alloc(xx, yy)
        type(dt), intent(in) :: xx(:)
        type(dt), intent(out), allocatable :: yy(:)
        allocate (yy(size(xx)))
        yy = xx
    end subroutine set_alloc
    elemental logical function odd(x)
        type(dt), intent(in) :: x
        odd = mod(x%d, 2) == 1
    end function odd
end module m

program t22
    use m
    implicit none
    type(dt), allocatable :: a(:), b(:)
    a = [dt(1), dt(2), dt(3)]
    b = pack(a, odd(a))
    print *, size(b), b%d
    call set_alloc(pack(a, a%d > 1), b)
    print *, size(b), b%d
end program t22
