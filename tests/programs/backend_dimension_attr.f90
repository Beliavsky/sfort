! The Fortran backend keeps the DIMENSION attribute only where it gives two
! or more of the entities declared their shape (a and b); elsewhere each
! entity has its own, c(n), as is easier to read. An entity with a shape of
! its own (e(2)) does not count.
program backend_dimension_attr
  implicit none
  integer, parameter :: n = 3
  real, dimension(n) :: a, b
  real, dimension(n) :: c
  real, dimension(2*n) :: d, e(2)
  integer, dimension(*), parameter :: p = [1, 2, 3]
  real, allocatable, dimension(:) :: w
  character(len=4), dimension(2) :: s
  a = 1.0
  b = 2.0
  c = a + b
  d = 0.5
  e = 4.0
  allocate (w(n))
  w = c
  s = ['ab', 'cd']
  print *, a, b, c, sum(d), e, p, w, s
end program backend_dimension_attr
! EMIT-CONTAINS: real, dimension(n) :: a, b
! EMIT-CONTAINS: real :: c(n), d(2*n), e(2)
! EMIT-CONTAINS: p(*) = [1, 2, 3]
! EMIT-CONTAINS: real, allocatable :: w(:)
! EMIT-CONTAINS: character(len=4) :: s(2)
! EMIT-LACKS: dimension(2*n)
! EMIT-LACKS: dimension(:)
