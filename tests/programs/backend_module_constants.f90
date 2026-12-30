! The backend declares once, in the module it makes of the external
! procedures, a named constant that two or more of them define alike, PRIVATE
! to the module; a procedure that defines it otherwise keeps its own (twice,
! whose rk differs), as does one whose definition names a constant it defines
! otherwise (twice's c, of its own rk), and a procedure that defines it alone
! keeps it too.
program backend_module_constants
    implicit none
    real(kind(1.0d0)) :: y, area
    integer :: twice
    call scale(2.0d0, y)
    print *, y, twice(3), area(1.0d0)
    call other()
end program backend_module_constants

subroutine scale(x, y)
    implicit none
    integer, parameter :: rk = kind(1.0d0)
    real(rk), parameter :: c = 1.5_rk
    real(rk), intent(in) :: x
    real(rk), intent(out) :: y
    y = c*x
end subroutine scale

integer function twice(n)
    implicit none
    integer, parameter :: rk = kind(1.0)
    real(rk), parameter :: c = 1.5_rk
    integer, intent(in) :: n
    real(rk) :: t
    t = n
    twice = int(2*t*c)
end function twice

function area(r)
    implicit none
    integer, parameter :: rk = kind(1.0d0)
    real(rk), parameter :: c = 1.5_rk
    real(rk) :: area
    real(rk), intent(in) :: r
    area = c*r*r
end function area

subroutine other()
    implicit none
    integer, parameter :: rk = kind(1.0d0)
    integer, parameter :: m = 7
    print *, rk, m
end subroutine other
! EMIT-CONTAINS: integer, parameter, private :: rk = kind(1.0d0)
! EMIT-CONTAINS: real(rk), parameter, private :: c = 1.5_rk
! EMIT-CONTAINS: integer, parameter :: rk = kind(1.0)
! EMIT-CONTAINS: real(rk), parameter :: c = 1.5_rk
! EMIT-CONTAINS: integer, parameter :: rk = dp, m = 7
