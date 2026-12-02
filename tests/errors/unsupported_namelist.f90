program p
integer :: i = 1
real :: x = 2
namelist /nl/ i, x
write (*, nml=nl)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_namelist.f90:4:1: error: NAMELIST statements are not supported yet
