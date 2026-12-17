! REAL(16) components, CLASS(*) arrays of REAL(16), mixed-kind arithmetic,
! pointers, ALLOCATABLE scalars, DATA, SELECTED_REAL_KIND(30) and the
! IEEE_ARITHMETIC functions of REAL(16) values.
module real_kind16_types_m
  use, intrinsic :: iso_fortran_env, only: real128
  use, intrinsic :: ieee_arithmetic
  implicit none
  integer, parameter :: qp = selected_real_kind(30)
  type :: pt
    real(qp) :: x = 1.0_qp / 7
    real(qp), allocatable :: h(:)
  end type
contains
  elemental real(qp) function sq(x)
    real(qp), intent(in) :: x
    sq = x * x
  end function
  subroutine all_of(a)
    class(*), intent(in) :: a(:)
    select type (a)
    type is (real(real128)); print *, 'r128', size(a), a(2)
    type is (real(8)); print *, 'r8'
    class default; print *, 'other'
    end select
  end subroutine
  real(qp) function total(a)
    real(qp), intent(in) :: a(:)
    total = sum(a)
  end function
end module
program real_kind16_types
  use real_kind16_types_m
  implicit none
  type(pt) :: p
  real(qp) :: q, arr(3), z
  real(qp), allocatable :: al
  real(qp), pointer :: pp
  real(qp), target :: tg
  real(qp), parameter :: pa(2) = [1.0_qp, 2.0_qp] / 3
  integer :: n = 3
  real(8) :: d = 0.1d0
  data arr / 1.0_qp, 2.0_qp, 3.0_qp /
  print *, qp, p%x
  allocate (p%h(2)); p%h = [5, 6]
  print *, p%h, total(p%h)
  q = d + n * p%x
  print *, q, d * q, q / n, n ** 2 * q
  print *, sq(arr), sq(pa)
  allocate (al); al = 2.5_qp
  tg = 3; pp => tg; pp = pp + al
  print *, al, tg
  call all_of(arr)
  call all_of([1d0])
  z = 0
  print *, ieee_is_nan(z/z), ieee_is_finite(1/z), ieee_value(z, ieee_positive_inf), ieee_class(q) == ieee_positive_normal
  print *, huge(q) / 2 > huge(1d0), q > 0 .and. q < 1, q == p%x * n + d
  print '(es12.4e3, en14.4, f8.3, g12.4, e15.6)', q, q, q, q, q
  print *, max(1, 2) * pa(2), real(d, qp), real(d, qp) == d, int(q * 1e17_qp, 8)
end program
