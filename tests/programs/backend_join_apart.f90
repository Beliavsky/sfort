! Declarations of the same type and attributes joined though others come
! between them: not where the later one refers to something declared
! between (B(M) is not joined to A), nor across a comment, nor a type's
! components, whose order is kept.
module backend_join_apart_m
  implicit none
  double precision :: dsctol, errori, xleft(50), xright(50)
  integer :: brk, both
  double precision :: factor(20)
  integer :: ibreak, interp
  logical :: discrd
  double precision :: buffer
  type :: pt
    real :: x
    integer :: k
    real :: y
  end type pt
end module backend_join_apart_m
subroutine s(n, w)
  use backend_join_apart_m
  implicit none
  integer :: n
  real :: a(3)
  integer, parameter :: m = 2
  real :: w(n)
  real :: b(m)
  real :: d(n)
  ! a comment breaks the run
  real :: c
  integer, parameter :: p = 2
  real, parameter :: q = 1.5
  integer, parameter :: r = p + 1
  type(pt) :: z
  z = pt(1.0, 2, 3.0)
  a = [1, 2, 3]
  w = 1
  b = 2; d = 4
  c = 3
  errori = 0; xright = 0; brk = 0; both = 0; factor = 0; ibreak = 0; interp = 0; discrd = .false.
  dsctol = 1; xleft = 2; buffer = q
  print *, a, w, b, c, r, z%x, z%k, z%y, sum(xleft), buffer, d, errori, xright(1), brk, both, factor(1), ibreak, interp, discrd
end subroutine s
program backend_join_apart
  real :: w(2)
  call s(2, w)
end program backend_join_apart
! EMIT-CONTAINS: real(kind=dp) :: dsctol, errori, xleft(50), xright(50), factor(20), buffer
! EMIT-CONTAINS: integer :: brk, both, ibreak, interp
! EMIT-CONTAINS: real :: b(m), d(n)
! EMIT-CONTAINS: integer, parameter :: p = 2, r = p + 1
! EMIT-CONTAINS: real :: x
