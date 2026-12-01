program p
    implicit none
    integer :: n
    intent(in) :: n
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: attr_intent_not_dummy.f90:3:16: error: "n" is not a dummy argument, so it cannot have INTENT
