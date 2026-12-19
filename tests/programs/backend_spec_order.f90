! SFORT-OPTIONS: --implicit-typing
! The declarations of a procedure's dummy arguments first, in the order
! of the argument list, after what they refer to (N before A(N), NMAX
! before X(NMAX)); a declaration of dummies and locals split; the comments
! describing the procedure before the declarations of what was typed
! implicitly; a comment stays with the declaration after it.
subroutine rsort(a, n)
!-----------------------------------------------------------------------
!     THE SHELL SORTING PROCEDURE IS USED TO REORDER THE ELEMENTS OF A
!-----------------------------------------------------------------------
  real a(n)
  integer k(10)
  data k /1, 4, 13, 40, 121, 364, 1093, 3280, 9841, 29524/
  s = 0
  do i = 1, n
    s = s + a(i)
  end do
  a(1) = s + k(1)
end subroutine rsort
subroutine two(x, m, y, w)
  implicit none
  integer, parameter :: nmax = 5
  real :: t, x(nmax), u
  integer :: m, j
  ! the work array
  real :: w(m)
  type :: pt
    real :: v
  end type pt
  type(pt) :: z
  real :: y
  z%v = 0
  t = 1; u = 2
  do j = 1, m
    w(j) = x(j)*t + u + y + z%v
  end do
end subroutine two
program backend_spec_order
  implicit none
  real :: a(3) = [1., 2., 3.], x(5) = 1, w(2)
  call rsort(a, 3)
  print *, a
  call two(x, 2, 1.0, w)
  print *, w
end program backend_spec_order
! EMIT-CONTAINS: !     THE SHELL SORTING PROCEDURE IS USED TO REORDER THE ELEMENTS OF A
! EMIT-CONTAINS: integer, intent(in) :: n
! EMIT-CONTAINS: real, intent(inout) :: a(n)
! EMIT-CONTAINS: integer, parameter :: nmax = 5
! EMIT-CONTAINS: real, intent(in) :: x(nmax)
! EMIT-CONTAINS: real :: t, u
