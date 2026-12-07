! BOZ literal constants where F2023 allows them: assigned to, or initializing,
! an INTEGER or REAL variable, named constant or component (a REAL takes the
! bits, as REAL(z'..', KIND) does), and items of INTEGER and REAL array
! constructors. gfortran 17 rejects these; ifx gives the values in
! boz_f2023.out (rfortran converts the value, not the bits, for REAL).
module boz_f2023_m
implicit none
integer, parameter :: mask = z'FF00'
integer(8) :: big = z'7FFFFFFFFFFFFFFF'
type :: t
   integer :: flags = b'1010'
   real :: r = z'40490FDB'
end type t
end module boz_f2023_m
program boz_f2023
use boz_f2023_m
implicit none
integer :: i = z'FF', a(4)
integer :: v(3) = [integer :: z'10', o'17', b'101']
real :: r, w(2)
double precision :: d = z'3FF8000000000000'
type(t) :: x
integer :: j
print *, i, v, mask, big
i = z'7F'
print *, i
r = z'3F800000'
d = z'4000000000000000'
print *, r, d
w = z'40000000'
a = o'777'
print *, w, a
a = [integer :: (z'1', j = 1, 2), b'11', o'10']
print *, a
print *, [real(8) :: z'3FF0000000000000', 2]
print *, x%flags, x%r
end program boz_f2023
