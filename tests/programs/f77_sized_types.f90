! Sized types of old code (an extension): REAL*8, REAL*4, COMPLEX*16 (kind
! 8), COMPLEX*8, INTEGER*4, INTEGER*8, LOGICAL*4, LOGICAL*1, CHARACTER*5,
! in declarations and as function types (REAL*8 FUNCTION).
program f77_sized_types
real*8 :: x = 1.5d0
real*4 y
complex*16 :: z = (1d0, 2d0)
complex*8 w
integer*4 :: i = 3
integer*8 big
logical*4 :: l = .true.
logical*1 b
character*5 name
double complex :: dz = (3d0, 4d0)
y = 2.5
w = (1.0, -1.0)
big = 2_8**40
b = .false.
name = 'abcde'
print *, x, y, z, w, i, big, l, b, name, abs(dz)
print *, kind(x), kind(y), kind(z), kind(w), kind(i), kind(big), kind(l), kind(b)
print *, f(2.0d0), g(3)
contains
real*8 function f(t)
   real*8, intent(in) :: t
   f = t * x
end function f
integer*8 function g(k)
   integer*4, intent(in) :: k
   g = k * big
end function g
end program f77_sized_types
