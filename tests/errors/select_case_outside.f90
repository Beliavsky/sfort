program p
    implicit none
    case (1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_case_outside.f90:3:5: error: CASE without a matching SELECT CASE
