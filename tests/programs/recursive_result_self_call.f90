! A recursive external function with a RESULT name calls itself: in the
! function its type is the result's (sfort once asked for a declaration).
program recursive_result_self_call
  implicit none
  real, external :: countdown
  print *, countdown(4.0)
end program recursive_result_self_call

recursive function countdown(x) result(r)
  implicit none
  real, intent(in) :: x
  real :: r
  if (x < 1) then
    r = 0
  else
    r = 1 + countdown(x - 1)
  end if
end function countdown
