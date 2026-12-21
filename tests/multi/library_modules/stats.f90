function r8_mean ( n, x )

!*****************************************************************************80
!
!! r8_mean() returns the mean of a vector.
!
  implicit none

  integer, parameter :: rk = kind ( 1.0D+00 )

  integer n
  real ( kind = rk ) r8_mean
  real ( kind = rk ) x(n)

  r8_mean = sum ( x(1:n) ) / real ( n, kind = rk )

  return
end
subroutine r8vec_scale ( n, s, x )

!*****************************************************************************80
!
!! r8vec_scale() multiplies a vector by a scalar.
!
  implicit none

  integer, parameter :: rk = kind ( 1.0D+00 )

  integer n
  real ( kind = rk ) s
  real ( kind = rk ) x(n)

  x(1:n) = s * x(1:n)

  return
end
function r8_integral ( f, a, b, n )

!*****************************************************************************80
!
!! r8_integral() estimates the integral of f over [a,b] by the midpoint rule.
!
  implicit none

  integer, parameter :: rk = kind ( 1.0D+00 )

  real ( kind = rk ) a
  real ( kind = rk ) b
  real ( kind = rk ), external :: f
  real ( kind = rk ) h
  integer i
  integer n
  real ( kind = rk ) r8_integral

  h = ( b - a ) / real ( n, kind = rk )
  r8_integral = 0.0D+00
  do i = 1, n
    r8_integral = r8_integral + h * f ( a + ( real ( i, kind = rk ) - 0.5D+00 ) * h )
  end do

  return
end
function r8_unused ( x )

!*****************************************************************************80
!
!! r8_unused() is called by nothing here, but is part of the library.
!
  implicit none

  integer, parameter :: rk = kind ( 1.0D+00 )

  real ( kind = rk ) r8_unused
  real ( kind = rk ) x

  r8_unused = 2.0D+00 * x

  return
end
function month_name ( m )

!*****************************************************************************80
!
!! month_name() returns the first three letters of the name of month M.
!
  implicit none

  character ( len = 3 ) month_name
  integer m
  character ( len = 3 ), parameter, dimension(12) :: names = (/ &
    'Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', &
    'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec' /)

  if ( m < 1 .or. 12 < m ) then
    month_name = '???'
  else
    month_name = names(m)
  end if

  return
end
subroutine r8vec_ramp ( n, x )

!*****************************************************************************80
!
!! r8vec_ramp() sets X(I) = I; a negative N asks only for the default size,
!  returned in N. (N is changed only sometimes: in a library, whose users'
!  calls are not seen, it gets no INTENT, since a user may pass a constant.)
!
  implicit none

  integer, parameter :: rk = kind ( 1.0D+00 )

  integer i
  integer n
  real ( kind = rk ) x(*)

  if ( n < 0 ) then
    n = 4
    return
  end if

  do i = 1, n
    x(i) = real ( i, kind = rk )
  end do

  return
end
subroutine count_call ( )

!*****************************************************************************80
!
!! count_call() counts its calls in COMMON /calls/, which the program also
!  declares: a library's COMMON blocks stay COMMON, shared with its users.
!
  implicit none

  integer ncall
  common /calls/ ncall

  ncall = ncall + 1

  return
end
