! The degree and half-revolution trigonometric functions (F2023), SIND ...
! ATAN2D and SINPI ... ATAN2PI, of both kinds, elemental, and of constant
! arguments, which gfortran folds correctly rounded (its run-time values
! may differ in the last bit); SELECTED_LOGICAL_KIND and the LOGICAL8 ...
! REAL16 constants of ISO_FORTRAN_ENV.
program trig_degrees_pi
use, intrinsic :: iso_fortran_env, only: logical8, logical16, logical32, logical64, real16
implicit none
real :: x = 30.0, y = 1.0, v(5) = [0.0, 45.0, 90.0, 180.0, -270.0]
double precision :: d = 0.25d0, e(4) = [0d0, 0.5d0, 1d0, -0.75d0], z
real, parameter :: s30 = sind(30.0), half = cospi(1.0/3)
integer, parameter :: lk = selected_logical_kind(32)
logical(lk) :: flag = .true.
integer :: i
print *, sind(x), cosd(x), tand(x), asind(0.5*y), acosd(0.5*y), atand(y)
print *, atan2d(y, y), atand(y, -y), atan2d(-y, -y)
print *, sinpi(d), cospi(d), tanpi(d), asinpi(2*d), acospi(2*d), atanpi(4*d)
print *, atan2pi(1d0, 1d0), atanpi(-1d0, 1d0)
print *, sind(v)
print *, cosd(v)
print *, sinpi(e), cospi(e), atan2pi(e, 1d0)
print *, sind(dble(x)), atand(2.0d0), tand(45d0), cosd(90.0)
! Constant arguments.
print *, sind(30.0), cosd(60.0), asind(0.5), acosd(0.5d0), asinpi(0.5d0), acospi(0.5d0)
print *, sind(180.0), sind(-180d0), sinpi(1d0), tand(180.0), cospi(-1.5), atan2d(1.0, 3.0)
print *, s30, half
do i = 1, 7
   z = 0.1d0*i
   print '(4es25.16)', sinpi(z), cospi(z), asind(z), atanpi(z)
end do
print *, selected_logical_kind(1), selected_logical_kind(8), selected_logical_kind(9), selected_logical_kind(64), &
         selected_logical_kind(65), selected_logical_kind(200)
print *, logical8, logical16, logical32, logical64, real16, lk, flag
end program trig_degrees_pi
