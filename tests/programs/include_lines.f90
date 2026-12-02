! INCLUDE lines: declarations and statements, a nested INCLUDE in a
! subdirectory, and INCLUDE inside a procedure and a module.
module shapes
    implicit none
    include 'include_files/constants.inc'
contains
    real function circle_area(r)
        real, intent(in) :: r
        circle_area = pi * r**2
    end function circle_area
end module shapes

program include_lines
    use shapes
    implicit none
    INCLUDE "include_files/counters.inc"   ! the counters
    n = 3
    include 'include_files/report.inc'
    call twice(n)
    print *, n, circle_area(2.0)
contains
    subroutine twice(k)
        integer, intent(inout) :: k
        include 'include_files/body.inc'
    end subroutine twice
end program include_lines
