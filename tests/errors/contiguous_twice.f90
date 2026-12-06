program p
real, pointer :: a(:)
contiguous :: a
contiguous :: a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: contiguous_twice.f90:4:15: error: CONTIGUOUS is given twice for "a"
