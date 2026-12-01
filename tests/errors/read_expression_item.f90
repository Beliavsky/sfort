program p
    implicit none
    integer :: k
    read *, k + 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: read_expression_item.f90:4:15: error: a READ item must be a variable
