program p
    implicit none
    integer :: n
    n = '12'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_assign_mismatch.f90:4:5: error: cannot assign a CHARACTER value to INTEGER(4) "n"
