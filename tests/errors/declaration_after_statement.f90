program declaration_after_statement
  implicit none
  integer :: n
  n = 1
  integer :: m
end program declaration_after_statement
! EXPECT-EXIT: 1
! EXPECT-STDERR: declaration_after_statement.f90:5:3: error: declarations must come before executable statements
