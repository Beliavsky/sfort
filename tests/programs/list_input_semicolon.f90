! List-directed input with DECIMAL='POINT': a ";" by itself after the first
! item is a null value, as gfortran reads it (the standard makes ";" a
! separator only with DECIMAL='COMMA'); attached to a value, an error.
program semi2
implicit none
integer :: i(3), k, ios
character(len=20) :: lines(6), s
real :: r(2)
lines = [character(20) :: '1 2 ; 3', '1 2;3', '1;2 3', '1 ;', '; 5 6', '1 2 3;']
do k = 1, 6
   i = -9
   read (lines(k), *, iostat=ios) i
   print '(a, 3i4, a, i0)', lines(k)(1:8), i, '  iostat=', ios
end do
r = -1
s = '1,5 ; 2,5'
read (s, *, decimal='comma', iostat=ios) r
print *, r, ios
end program semi2
