program mod_zero
  implicit none
  integer :: i, j
  j = 0
  i = mod(10, j)
end program mod_zero
! EXPECT-EXIT: 2
! EXPECT-STDERR: mod_zero.f90:5:7: error: MOD with a zero second argument
