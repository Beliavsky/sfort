program parameters
  implicit none
  integer, parameter :: dp = kind(1.0d0), sp = kind(1.0)
  integer, parameter :: i8 = selected_int_kind(18), wp = selected_real_kind(15, 307)
  integer, parameter :: n = 10, m = n * n + 1, p = 2**n - 1
  real(dp), parameter :: pi = 4 * atan(1.0_dp), half = 0.5_dp
  real(kind=sp), parameter :: third = 1.0_sp / 3
  integer(i8), parameter :: big = huge(1_i8) / 2
  logical, parameter :: debug = .false., ready = n > 5
  real(wp) :: x
  integer(kind=8) :: k
  x = pi * half
  k = big
  print *, dp, sp, i8, wp, n, m, p
  print *, pi, half, third, big, debug, ready
  print *, x, k, kind(x), kind(k), 1.5_dp, 7_i8
  print *, selected_real_kind(6), selected_real_kind(p=15), selected_int_kind(5)
end program parameters
