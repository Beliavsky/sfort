! A program that uses quadruple precision where the processor has it and
! double precision where not: sfort has REAL kinds 4, 8 and 16, as gfortran
! has, so it runs in quadruple precision. gfortran also has kind 10, so
! REAL_KINDS has 4 elements there and 3 in sfort: the output is in
! iso_fortran_env_quad_fallback.out.
! BACKEND-SKIP: the compiled program has gfortran's kinds
program iso_fortran_env_quad_fallback
  use, intrinsic :: iso_fortran_env, only: real16, real64, real128, real_kinds
  implicit none
  integer, parameter :: qp = merge(real128, real64, real128 > 0)
  integer, parameter :: sk = selected_real_kind(30)
  integer, parameter :: wp = merge(sk, selected_real_kind(15), sk > 0)
  real(qp) :: x
  real(wp) :: y
  x = 1
  y = 2
  print *, real16, real128, sk, size(real_kinds), maxval(real_kinds)
  print *, qp, wp, precision(x), precision(y)
  print '(f20.16)', x / 3, sqrt(y)
  print *, selected_real_kind(6, 37), selected_real_kind(15, 307), selected_real_kind(16, 0), &
           selected_real_kind(0, 308), selected_real_kind(16, 308), selected_real_kind(6, radix=10)
end program iso_fortran_env_quad_fallback
