program p
integer :: x = 0
character(len=20) :: line
namelist /g/ x
line = '&h x = 1 /'
read (line, nml=g)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: namelist_missing_group.f90:6:1: error: end of file: no namelist group &G
