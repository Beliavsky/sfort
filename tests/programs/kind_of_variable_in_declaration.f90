! KIND of a variable in the type-spec of a procedure's declarations: of a
! local variable, of an earlier dummy for another dummy, and of a dummy for
! the result (as M_orderpack's follow.f90 declares real(kind(xvalt)) locals).
module m
  implicit none
contains
  function twice(x, y) result(r)
    real(8), intent(in) :: x(:)
    real(kind(x)), intent(in) :: y
    real(kind(x)) :: r
    real :: z
    real(kind(z)) :: w
    w = 1.5
    r = 2*x(1) + y
    print *, kind(y), kind(r), kind(w)
  end function
end module
program kind_of_variable_in_declaration
  use m
  implicit none
  interface
    subroutine s(x)
      real, dimension(:), intent(in) :: x
    end subroutine
  end interface
  real :: a(3) = [3., 1., 2.]
  real(8) :: t
  t = twice([1d0, 2d0], 0.25d0)
  print *, t
  call s(a)
end program
subroutine s(x)
  real, dimension(:), intent(in) :: x
  real (kind(x)) :: y
  integer (kind(1_8)) :: n
  y = x(1)
  n = huge(n)
  print *, y, kind(y), n
end subroutine
