! A NAMELIST group written with NML=.
program namelist_basic
integer :: i = 1
real :: x = 2
namelist /nl/ i, x
write (*, nml=nl)
end program namelist_basic
