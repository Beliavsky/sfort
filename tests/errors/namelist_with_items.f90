program p
integer :: x = 1
namelist /g/ x
write (*, nml=g) x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: namelist_with_items.f90:4:1: error: a namelist WRITE has no output items
