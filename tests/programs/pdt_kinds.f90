! Parameterized derived types: instances of other kinds, a component of a
! parameterized type in another type, arrays of them. gfortran 17 fails on
! this program: an internal compiler error for matrix(rows=4, cols=1, k=4)
! and for LEN of a CHARACTER component whose length is a LEN parameter, and
! "Cannot convert TYPE(matrix) to TYPE(PDTmatrix_4)" for the component. The
! expected output, checked with ifx 2025, is in pdt_kinds.out.
module mats
implicit none
type :: matrix(k, rows, cols)
   integer, kind :: k = 8
   integer, len :: rows, cols
   real(k) :: a(rows, cols)
   character(len=rows) :: tag
end type
type :: holder
   type(matrix(4, 3, 1)) :: m
   integer :: id = 0
end type
end module mats

program pdt_kinds
use mats
implicit none
type(matrix(rows=4, cols=1, k=4)) :: y
type(matrix(8, 2, 1)) :: xs(3)
type(holder) :: h
integer :: i
print *, y%k, y%rows, size(y%a), kind(y%a), len(y%tag)
y%a(:, 1) = [1, 2, 3, 4]
y%tag = 'four'
print *, sum(y%a), y%tag
do i = 1, 3
   xs(i)%a = i
end do
print *, xs(2)%rows, sum(xs(2)%a), xs(3)%a, kind(xs(1)%a(1, 1))
h%m%a(:, 1) = [1, 2, 3]
h%id = 7
print *, h%m%rows, h%m%k, h%m%a, kind(h%m%a), h%id
end program pdt_kinds
