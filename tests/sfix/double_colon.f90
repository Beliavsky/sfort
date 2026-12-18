! SFIX-OPTIONS: --double-colon
! "::" added to type declarations without it, also in a derived type and
! an interface body; those with it, and other statements, stay as they are.
module shapes
  implicit none
  type point
    real x, y
  end type point
  interface
    real function area(r)
      real r
    end function area
  end interface
end module shapes
program dc
  use shapes
  implicit none
  integer i, n
  real, dimension(3) :: v
  character*5 word
  double precision d
  type(point) p
  n = 3
  v = [(real(i), i = 1, n)]
  word = 'abc'
  d = 1d0/3
  p = point(1., 2.)
  print *, sum(v), word, d, p%x + p%y
end program dc
real function area(r)
  real r
  area = 3.14159*r*r
end function area
