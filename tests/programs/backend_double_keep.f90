! SFORT-OPTIONS: --double-precision=keep
! --double-precision=keep: the backend writes DOUBLE PRECISION and DBLE as
! the source has them (backend_double_kinds.f90 shows the default).
program backend_double_keep
  implicit none
  double precision :: x
  integer :: n
  n = 3
  x = dble(n)/2
  print *, x
end program backend_double_keep
! EMIT-CONTAINS: double precision :: x
! EMIT-CONTAINS: x = dble(n) / 2
! EMIT-LACKS: sfort_kinds
