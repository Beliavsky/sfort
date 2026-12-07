! NAMELIST output: the line breaks after five and then six values, an empty
! array, nested structures, and arrays of rank 2.
program namelist_breaks
implicit none
integer :: a5(5) = [1,2,3,4,5], a6(6) = [1,2,3,4,5,6], a11(11), e(0), k
character(len=1) :: s(7) = ['a','b','c','d','e','f','g']
character(len=2) :: t = 'xy'
namelist /g/ a5, a6, a11, e, s, t
a11 = [(k, k = 1, 11)]
write (*, nml=g)
write (*, nml=g, delim='none')
call namelist_breaks_more()
end program namelist_breaks

subroutine namelist_breaks_more()
implicit none
integer :: a(7) = [1,2,3,4,5,6,7], b(7) = [1,1,2,3,4,5,6], c(3) = [9,8,7]
real :: r(8) = [1,2,3,4,5,6,7,8]
character(len=1) :: s(8) = ['a','b','c','d','e','f','g','h']
integer :: m(2,2) = reshape([1,2,3,4],[2,2])
type :: inner
   integer :: k(2)
end type
type :: outer
   type(inner) :: q
   integer :: j = 5
end type
type(outer) :: o
namelist /g/ c, a, b, r, s, m, o
o%q%k = [3, 4]
write (*, nml=g)
end subroutine namelist_breaks_more
