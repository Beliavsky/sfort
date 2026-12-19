! SFORT-OPTIONS: --keep-external
! The backend writes IMPLICIT NONE (TYPE, EXTERNAL) (F2018) and declares
! EXTERNAL each procedure a unit calls without an interface: here, with
! --keep-external, the external procedures; not intrinsics, statement
! functions. A procedure that
! references a dummy function gets plain IMPLICIT NONE, which gfortran
! needs (docs/compiler-bugs.md).
program main
  double precision x, sq
  double precision, external :: g
  sq(x) = x*x
  x = 2.0d0
  call scale(x, 3)
  print *, x, g(x), sqrt(x), sq(x)
  call apply(x, g)
  print *, x
end program main

subroutine scale(x, n)
  double precision x
  integer n
  x = x*n
  call report(x)
end subroutine scale

subroutine report(x)
  double precision x
  print *, 'x =', x
end subroutine report

double precision function g(y)
  double precision y
  g = y + 1
end function g

subroutine apply(x, f)
  double precision x, f
  x = f(x)
end subroutine apply
! EMIT-CONTAINS: implicit none (type, external)
! EMIT-CONTAINS: external :: scale, apply
! EMIT-CONTAINS: external :: report
! EMIT-LACKS: external :: sqrt
