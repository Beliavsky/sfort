! Statement functions written as internal functions (pure, their dummies
! INTENT(IN)), their declarations in the host dropped, a dummy's name kept
! where the host uses it as a variable (x); added to a CONTAINS that
! exists (in WITH_INTERNAL); not in an internal procedure, which cannot
! have one (INNER keeps its statement function).
program backend_stmt_functions
  implicit none
  real :: a, f, x, y, g, t
  double precision :: d, dx
  integer :: k, i
  f(x, y) = a*x + sqrt(y)
  g(t) = f(t, 4.0) + 1.0
  d(dx) = dx*2.0d0
  k(i) = i + 1
  a = 2.0
  x = 3.0
  print *, f(1.0, 9.0), g(2.0), d(1.5d0), k(3), x
  call with_internal(2.0)
contains
  subroutine inner(v)
    real, intent(in) :: v
    real :: h, w
    h(w) = 2*w
    print *, h(v)
  end subroutine inner
end program backend_stmt_functions

subroutine with_internal(v)
  implicit none
  real, intent(in) :: v
  real :: sq, s
  sq(s) = s*s
  call show(sq(v))
contains
  subroutine show(r)
    real, intent(in) :: r
    print *, r
  end subroutine show
end subroutine with_internal
! EMIT-CONTAINS: pure function f(x, y) result(f_res)
! EMIT-CONTAINS: real, intent(in) :: x, y
! EMIT-CONTAINS: f_res = a*x + sqrt(y)
! EMIT-CONTAINS: g_res = f(t, 4.0) + 1.0
! EMIT-CONTAINS: real(kind=dp), intent(in) :: dx
! EMIT-CONTAINS: integer, intent(in) :: i
! EMIT-CONTAINS: real :: a, x
! EMIT-CONTAINS: pure function sq(s) result(sq_res)
! EMIT-CONTAINS: h(w) = 2*w
! EMIT-LACKS: f(x, y) = a
! EMIT-LACKS: real :: a, f
