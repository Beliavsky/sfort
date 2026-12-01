module shapes
    implicit none
    type :: shape
        character(len=6) :: tag = 'shape'
    contains
        procedure :: area
        procedure :: describe
    end type shape
    type, extends(shape) :: circle
        real :: r = 1
    contains
        procedure :: area => circle_area
    end type circle
    type, extends(shape) :: square
        real :: side = 2
    contains
        procedure :: area => square_area
    end type square
contains
    real function area(s)
        class(shape), intent(in) :: s
        area = 0
    end function area
    real function circle_area(s)
        class(circle), intent(in) :: s
        circle_area = 3.0 * s%r**2
    end function circle_area
    real function square_area(s)
        class(square), intent(in) :: s
        square_area = s%side**2
    end function square_area
    subroutine describe(s)
        class(shape), intent(in) :: s
        print *, s%tag, s%area()
    end subroutine describe
    real function total_area(list)
        class(shape), intent(in) :: list(:)
        integer :: i
        total_area = 0
        do i = 1, size(list)
            total_area = total_area + list(i)%area()
        end do
    end function total_area
    subroutine grow(list, f)
        class(shape), intent(inout) :: list(:)
        real, intent(in) :: f
        integer :: i
        do i = 1, size(list)
            select type (x => list(i))
            type is (circle)
                x%r = x%r * f
            type is (square)
                x%side = x%side * f
            end select
        end do
    end subroutine grow
end module shapes

program class_arrays
    use shapes
    implicit none
    class(shape), allocatable :: a(:), b(:)
    type(circle) :: cs(3)
    integer :: i
    allocate (circle :: a(3))
    print *, size(a), allocated(a), lbound(a), ubound(a)
    do i = 1, 3
        select type (x => a(i))
        type is (circle)
            x%r = real(i)
            x%tag = 'circ'
        end select
    end do
    do i = 1, size(a)
        call a(i)%describe()
    end do
    print *, total_area(a)
    call grow(a, 2.0)
    print *, total_area(a)
    deallocate (a)
    print *, allocated(a)
    allocate (b(0:1), source=square('sq', 3.0))
    print *, lbound(b), ubound(b), b(0)%area(), b(1)%tag
    call b(1)%describe()
    cs(2)%r = 5
    print *, total_area(cs)
    call grow(cs, 10.0)
    print *, cs%r
    allocate (a(2))
    print *, a(1)%area(), a(2)%tag
end program class_arrays
