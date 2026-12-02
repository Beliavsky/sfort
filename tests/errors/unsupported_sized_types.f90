program p
real*8 :: x = 1.5d0
complex*16 :: z = (1d0, 2d0)
integer*4 :: i = 3
logical*4 :: l = .true.
double complex :: w = (3d0, 4d0)
print *, x, z, i, l, abs(w)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_sized_types.f90:2:5: error: the nonstandard "*n" kind form is not supported; use (kind=n)
