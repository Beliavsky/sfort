! An undefined variable passed to an INTENT(IN) dummy: an error where the
! procedure uses the dummy.
! EXPECT-EXIT: 2
! EXPECT-STDERR: undefined_intent_in_used.f90:13:21: error: variable "b" is used before it is defined
program undefined_intent_in_used
implicit none
real :: hi
call show(2, hi)
contains
subroutine show(n, b)
integer, intent(in) :: n
real, intent(in) :: b
if (n > 1) print *, b
end subroutine show
end program undefined_intent_in_used
