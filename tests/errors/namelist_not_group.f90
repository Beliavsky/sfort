program p
integer :: x = 1
write (*, nml=x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: namelist_not_group.f90:3:15: error: "x" is not a namelist group
