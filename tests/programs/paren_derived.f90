module m
    implicit none
    type :: q
        integer :: k = 0
        real :: r = 0
    end type q
contains
    subroutine set_alloc(xx, yy)
        type(q), intent(in) :: xx(:)
        type(q), intent(out), allocatable :: yy(:)
        allocate (yy(size(xx)))
        yy = xx
    end subroutine set_alloc
    subroutine bump(a, b)
        type(q), intent(in) :: a
        type(q), intent(out) :: b
        b%k = a%k + 1
        b%r = a%r
    end subroutine bump
end module m

program t29
    use m
    implicit none
    type(q), allocatable :: yy(:)
    type(q) :: s
    integer :: n
    allocate (yy(5))
    yy%k = [1, 2, 3, 4, 5]
    n = 3
    call set_alloc((yy(:n)), yy)
    print *, size(yy), yy%k
    s = q(7, 1.5)
    call bump((s), s)
    print *, s
end program t29
