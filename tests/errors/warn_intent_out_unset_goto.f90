! -Wintent-out-unset through branches to labels: half's y is skipped by a
! GO TO to its end; whole's z is set on every path, one of them a GO TO
! back.
program warn_intent_out_unset_goto
  implicit none
  real :: r
  call half(2.0, r)
  print *, r
  call whole(-2.0, r)
  print *, r
contains
  subroutine half(x, y)
    real, intent(in) :: x
    real, intent(out) :: y
    if (x < 0) go to 10
    y = sqrt(x)
10  continue
  end subroutine half
  subroutine whole(x, z)
    real, intent(in) :: x
    real, intent(out) :: z
    real :: w
    w = x
10  if (w < 0) then
      w = -w
      go to 10
    end if
    z = sqrt(w)
  end subroutine whole
end program warn_intent_out_unset_goto
! SFORT-OPTIONS: -Wintent-out-unset
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_intent_out_unset_goto.f90:14:26: warning: dummy argument "y" is INTENT(OUT) but is not set on every path [-Wintent-out-unset]
