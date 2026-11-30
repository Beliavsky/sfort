program p
    implicit none
    integer :: i
    call random_number(i)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: random_number_integer.f90:4:24: error: this argument must be a REAL variable, not INTEGER(4)
