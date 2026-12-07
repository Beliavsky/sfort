program p
integer :: x(2) = 0
character(len=20) :: line
namelist /g/ x
line = '&g x = 1, 2, 3 /'
read (line, nml=g)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: namelist_too_many_values.f90:6:1: error: too many values for the namelist object X
