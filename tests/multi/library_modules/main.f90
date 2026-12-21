program main

!*****************************************************************************80
!
!! main() tests the library: the Fortran backend writes stats.f90 alone as
!  module stats_mod (every procedure, r8_unused too), then this program
!  using it, with --library-module stats_mod=stats.f90: the declarations of
!  the library's functions go, and the units calling them USE the module,
!  this file's own procedures (square, report) in a module of their own.
!
  implicit none

  integer, parameter :: rk = kind ( 1.0D+00 )

  real ( kind = rk ) r8_integral
  real ( kind = rk ) r8_mean
  real ( kind = rk ), external :: square
  real ( kind = rk ) x(4)
  integer ncall
  common /calls/ ncall

  ncall = 0
  call count_call ( )
  call count_call ( )
  write ( *, '(a,i2)' ) '  calls = ', ncall
  x = (/ 1.0D+00, 2.0D+00, 3.0D+00, 4.0D+00 /)
  write ( *, '(a,f8.4)' ) '  mean = ', r8_mean ( 4, x )
  call r8vec_scale ( 4, 0.5D+00, x )
  write ( *, '(a,4f8.4)' ) '  scaled = ', x
  write ( *, '(a,f10.6)' ) '  integral = ', r8_integral ( square, 0.0D+00, 1.0D+00, 100 )
  call report ( x )
  call r8vec_ramp ( 3, x )
  write ( *, '(a,4f8.4)' ) '  ramp = ', x

  stop
end
function square ( x )
  implicit none
  integer, parameter :: rk = kind ( 1.0D+00 )
  real ( kind = rk ) square
  real ( kind = rk ) x
  square = x * x
  return
end
subroutine report ( x )
!
!  (MONTH_NAME, a CHARACTER function of the library given only its type
!  here, is USEd from the module too.)
!
  implicit none
  integer, parameter :: rk = kind ( 1.0D+00 )
  character ( len = 3 ) month_name
  real ( kind = rk ) r8_mean
  real ( kind = rk ) x(4)
  write ( *, '(a,f8.4)' ) '  mean of scaled = ', r8_mean ( 4, x )
  write ( *, '(a,a3,1x,a3)' ) '  months 2 and 13: ', month_name ( 2 ), month_name ( 13 )
  return
end
