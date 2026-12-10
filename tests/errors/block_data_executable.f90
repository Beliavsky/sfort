block data
  integer :: n
  common /c/ n
  n = 1
end block data
program p
  integer :: n
  common /c/ n
  print *, n
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: block_data_executable.f90:4:3: error: BLOCK DATA can only have specification statements
