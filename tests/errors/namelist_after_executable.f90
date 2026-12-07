program p
integer :: x = 1
x = 2
namelist /g/ x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: namelist_after_executable.f90:4:1: error: NAMELIST statements must come before executable statements
