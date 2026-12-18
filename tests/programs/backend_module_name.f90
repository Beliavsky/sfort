! SFORT-OPTIONS: --module-name numlib
! --module-name names the module of external procedures. A procedure of
! the module calls another by host association; the program USEs those it
! calls, and its EXTERNAL statement and declaration of them go.
program module_name
    implicit none
    real, external :: twice
    external :: show
    call show(twice(1.5))
end program module_name

real function twice(x)
    implicit none
    real, intent(in) :: x
    twice = 2*x
end function twice

subroutine show(x)
    implicit none
    real, intent(in) :: x
    real, external :: twice
    print '(f6.2)', x, twice(x)
end subroutine show
! EMIT-CONTAINS: module numlib
! EMIT-CONTAINS: use numlib, only: show, twice
! EMIT-LACKS: external ::
