module constants
    implicit none
    private
    integer, parameter, public :: dp = kind(1.0d0)
    real(dp), parameter, public :: pi = 3.141592653589793_dp
    real(dp), parameter :: secret = 42.0_dp
end module constants

module shapes
    use constants
    implicit none
    private
    public :: circle_area, ring_area
    public dp
contains
    pure real(dp) function circle_area(r)
        real(dp), intent(in) :: r
        circle_area = pi * square(r)
    end function circle_area

    pure real(dp) function ring_area(r1, r2)
        real(dp), intent(in) :: r1, r2
        ring_area = circle_area(r2) - circle_area(r1)
    end function ring_area

    pure real(dp) function square(x)
        real(dp), intent(in) :: x
        square = x * x
    end function square
end module shapes

module counters
    implicit none
    public
    integer, parameter :: start = 10
    integer, parameter, private :: hidden = 99
contains
    pure integer function next(i)
        integer, intent(in) :: i
        next = i + step()
    end function next

    pure integer function step()
        step = hidden - 98
    end function step
end module counters

program access_demo
    use shapes
    use counters
    implicit none
    print *, circle_area(1.0_dp), ring_area(1.0_dp, 2.0_dp)
    print *, next(start), step()
end program access_demo
