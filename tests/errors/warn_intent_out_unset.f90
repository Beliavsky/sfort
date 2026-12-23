! -Wintent-out-unset: an INTENT(OUT) dummy one path leaves unset (STOP ends
! the other path, which needs none).
program warn_intent_out_unset
  implicit none
  real :: r
  call root(4.0, r)
  print *, r
contains
  subroutine root(x, y)
    real, intent(in) :: x
    real, intent(out) :: y
    if (x < 0) stop 'negative'
    if (x > 0) y = sqrt(x)
  end subroutine root
end program warn_intent_out_unset
! SFORT-OPTIONS: -Wintent-out-unset
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_intent_out_unset.f90:11:26: warning: dummy argument "y" is INTENT(OUT) but is not set on every path [-Wintent-out-unset]
