! John Burkardt's fd2d_heat_steady_test.f90:316: a routine declares
! x(n) with n = nx*ny = 861, and is passed the 41 x values (and in 9
! other programs: see code-bugs.md). Harmless while it uses only the
! elements it was given. A dummy array must not have more elements than
! its actual argument has from there on (F2018 15.5.2.11).
program burkardt_dummy_too_long
  implicit none
  real :: x(3) = [1.0, 2.0, 3.0]
  call show ( 6, x )
end program burkardt_dummy_too_long
subroutine show ( n, x )
  implicit none
  integer n
  real x(n)
  print *, x(1:3)
end subroutine show
