! NAMELIST output (F90), laid out as gfortran writes it: each type, arrays
! with repeat counts, NML= and the group as the format, DELIM= and DECIMAL=.
program namelist_output
implicit none
integer :: n = 3, v(4) = [1, 2, 2, 7]
real :: x = 1.5, w(2,2) = reshape([1., 2., 3., 4.], [2, 2])
double precision :: d = 0.1d0
character(len=5) :: s = 'ab'
character(len=3) :: names(2) = ['x  ', 'y''z']
logical :: flag = .true.
complex :: z = (1.0, -2.0)
integer(8) :: big = 123456789012_8
namelist /params/ n, x, s, flag
namelist /arrays/ v, w, names, z, d, big
write (*, nml=params)
write (*, nml=arrays)
write (*, arrays)
write (*, nml=params, delim='apostrophe')
write (*, nml=params, decimal='comma')
end program namelist_output
