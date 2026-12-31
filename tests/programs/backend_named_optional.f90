! The backend writes each argument given by position to an OPTIONAL dummy
! of a procedure with an explicit interface, and all after it, with their
! keywords: in a CALL, a function reference and the specific of a generic.
module bno_m
  implicit none
  interface scale
    module procedure scale_r
  end interface scale
contains
  subroutine show(a, b, c)
    integer, intent(in) :: a
    integer, intent(in), optional :: b, c
    print *, a, present(b), present(c)
  end subroutine show
  real function scale_r(x, by)
    real, intent(in) :: x
    real, intent(in), optional :: by
    scale_r = x
    if (present(by)) scale_r = x*by
  end function scale_r
end module bno_m

program backend_named_optional
  use bno_m
  implicit none
  call show(1)
  call show(1, 2)
  call show(1, 2, 3)
  call show(1, c=3)
  print *, scale(2.0), scale(2.0, 3.0), sum([1, 2], 1)
end program backend_named_optional
! EMIT-CONTAINS: call show(1, b=2, c=3)
! EMIT-CONTAINS: call show(1, b=2)
! EMIT-CONTAINS: call show(1, c=3)
! EMIT-CONTAINS: scale(2.0, by=3.0)
! EMIT-CONTAINS: sum([1, 2], dim=1)
