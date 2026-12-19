! IMPLICIT NONE (EXTERNAL) (F2018 8.7) requires a procedure referenced
! by its name to have the EXTERNAL attribute. A dummy function that has it
! (or an interface) satisfies that, but gfortran 16.2 and 17 reject the
! reference when the IMPLICIT NONE is in the procedure itself: "Dummy
! procedure 'f' at (1) requires an EXTERNAL attribute". (An internal
! procedure under its host's IMPLICIT NONE, or a CALL of a dummy
! subroutine, is accepted.) ifx 2025 compiles this and prints 6.0.
module gfortran_implicit_none_external_dummy_m
  implicit none (type, external)
contains
  real function half(x)
    real, intent(in) :: x
    half = x/2
  end function half
  real function twice(x, f)
    implicit none (type, external)
    real, intent(in) :: x
    real, external :: f
    twice = 4*f(x)
  end function twice
end module gfortran_implicit_none_external_dummy_m

program gfortran_implicit_none_external_dummy
  use gfortran_implicit_none_external_dummy_m
  implicit none (type, external)
  print *, twice(3.0, half)
end program gfortran_implicit_none_external_dummy
