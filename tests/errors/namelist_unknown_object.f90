program p
integer :: x = 1
character(len=20) :: line
namelist /g/ x
line = '&g y = 2 /'
read (line, nml=g)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: namelist_unknown_object.f90:6:1: error: "y" is not an object of namelist group G
