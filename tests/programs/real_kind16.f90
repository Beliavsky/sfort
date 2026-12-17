! REAL(16), quadruple precision, as gfortran's real(16): literals, arithmetic,
! conversions, comparisons, intrinsic functions and their constant folding,
! numeric inquiries, list-directed and formatted output, TRANSFER, and
! REAL(16) dummies, results and CLASS(*) values.
module real_kind16_m
  use, intrinsic :: iso_fortran_env, only: qp => real128, dp => real64, int64
  implicit none
contains
  function half(x) result(r)
    real(qp), intent(in) :: x
    real(qp) :: r
    r = x / 2
  end function
  subroutine bump(x)
    real(qp), intent(inout) :: x
    x = x + 1.0e-30_qp
  end subroutine
  subroutine show(v)
    class(*), intent(in) :: v
    select type (v)
    type is (real(qp)); print *, 'quad', v
    type is (real(dp)); print *, 'double', v
    class default; print *, 'other'
    end select
  end subroutine
end module
program real_kind16
  use real_kind16_m
  implicit none
  real(qp) :: a, b
  real(qp), parameter :: third = 1.0_qp/3
  character(16) :: c
  character(len=60) :: line
  integer(int64) :: n
  logical :: l
  a = 1
  call bump(a)
  print *, a - 1, half(3.0_qp), third
  b = max(a, 2.5_qp, third)
  print *, b, min(a, third), abs(-third), sign(third, -1.0_qp), mod(7.5_qp, 2.0_qp)
  l = a > 1
  print *, l, merge(0.0_qp, 1.0_qp, l)
  c = transfer(third, c)
  print *, transfer(c, a) == third
  write (line, '(1pg0)') third
  print '(a)', trim(line)
  write (line, '(g0)') third
  print '(a)', trim(line)
  n = nint(third * 1.0e18_qp, kind=int64)
  print *, n, floor(-third), ceiling(third), int(third*10)
  call show(third)
  call show(1.0_dp)
  line = '2.718281828459045235360287471352662497757'
  read (line, *) a
  print *, a, exp(1.0_qp) - a
  print *, real(a, 4), real(a, 8), dble(a), sqrt(-a) /= sqrt(-a)
  print *, fraction(a), exponent(a), nearest(a, 1.0_qp) - a, spacing(a), scale(a, 3)
  print *, a**3, a**0.5_qp, 2**a, a*(1.0_dp/3), log10(a), gamma(a), sind(30.0_qp)
  print '(f12.4, es14.5)', a, a
  print *, storage_size(a), kind(third), huge(1.0_qp) > huge(1.0_dp)
end program
