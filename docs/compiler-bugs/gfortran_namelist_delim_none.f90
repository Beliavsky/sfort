! gfortran 17: namelist output with DELIM='NONE' writes a second "," at each
! line break (",,", which reads back as a null value) and no separator after
! a CHARACTER value, so the strings of an array run together ("abcde,").
program gfortran_namelist_delim_none
implicit none
integer :: a(7) = [1, 2, 3, 4, 5, 6, 7]
character(len=1) :: s(3) = ['a', 'b', 'c']
namelist /g/ a, s
write (*, nml=g, delim='none')
end program gfortran_namelist_delim_none
