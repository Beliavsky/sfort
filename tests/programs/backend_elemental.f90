! SFORT-OPTIONS: --elemental
! --elemental: the external procedures that may be ELEMENTAL are written
! PURE ELEMENTAL: SQ, CUBE, CLIP and TWICE (their dummies and results
! scalar, every reference with scalars). Not: AREA2 (an array dummy),
! SCALED (a dummy in a bound), INTEG (a dummy procedure, and not pure),
! SHOUT (not pure), REC (recursive), HALF (an actual argument).
program main
  implicit none
  real :: v(3) = [1, 2, 3], w(2)
  integer :: k
  double precision, external :: integ, half
  real, external :: sq, cube, area2, scaled, shout, rec
  print *, sq(2.0), cube(3.0), area2(v), scaled(2.0, 3)
  call clip(v(1), 1.5)
  k = 0
  w(1) = shout(4.0)
  print *, v, w(1)
  print *, integ(sq2, 0d0, 1d0), integ(half, 0d0, 1d0), rec(4.0)
  w = 1
  call twice(w(1), 2)
  print *, w
contains
  double precision function sq2(x)
    double precision, intent(in) :: x
    sq2 = x*x
  end function sq2
end program main

real function sq(x)
  real, intent(in) :: x
  sq = x*x
end function sq

real function cube(x)
  real :: x
  cube = x*x*x
end function cube

real function area2(a)
  real :: a(3)
  area2 = sum(a)
end function area2

real function scaled(x, n)
  real :: x
  integer :: n
  real :: work(n)
  work = x
  scaled = sum(work)
end function scaled

subroutine clip(x, hi)
  real :: x, hi
  if (x > hi) x = hi
end subroutine clip

real function shout(x)
  real :: x
  print *, 'shout'
  shout = -x
end function shout

double precision function integ(f, a, b)
  double precision, external :: f
  double precision :: a, b
  integ = (b - a)*(f(a) + f(b))/2
end function integ

recursive function rec(x) result(r)
  real :: r
  real :: x
  if (x < 1) then
    r = 0
  else
    r = 1 + rec(x - 1)
  end if
end function rec

subroutine twice(x, n)
  real :: x
  integer :: n
  x = x*n
end subroutine twice

double precision function half(x)
  double precision, intent(in) :: x
  half = x/2
end function half
! EMIT-CONTAINS: pure elemental function sq(x) result(sq_res)
! EMIT-CONTAINS: pure elemental function cube(x) result(cube_res)
! EMIT-CONTAINS: pure elemental subroutine clip(x, hi)
! EMIT-CONTAINS: pure elemental subroutine twice(x, n)
! EMIT-CONTAINS: pure function area2(a) result(area2_res)
! EMIT-CONTAINS: pure function scaled(x, n) result(scaled_res)
! EMIT-CONTAINS: pure function half(x) result(half_res)
! EMIT-LACKS: elemental real function shout
! EMIT-LACKS: elemental recursive
