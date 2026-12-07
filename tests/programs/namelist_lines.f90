! NAMELIST output: long arrays over several lines, repeated values of each
! type, a structure's components, and DELIM="NONE" (whose odd separators
! gfortran writes too).
program namelist_lines
implicit none
type :: pt
   integer :: i = 1
   real :: r(2)
   character(len=2) :: c = 'hi'
end type pt
integer :: big(30), k
real :: same(3) = 5.0
character(len=2) :: cs(3) = 'ab'
type(pt) :: p, ps(2)
logical :: lg(4) = [.true., .true., .false., .true.]
namelist /g/ big, same, cs, p, lg
big = [(k*1000, k = 1, 30)]
p%r = 2.0
write (*, nml=g)
write (*, nml=g, delim='none')
end program namelist_lines
