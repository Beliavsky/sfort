program p
implicit none
integer :: x = 1
namelist /g/ x, y
write (*, nml=g)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: namelist_undeclared.f90:4:17: error: the namelist object "y" is not declared
