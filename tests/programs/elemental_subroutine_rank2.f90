! ELEMENTAL subroutines called with arrays of rank 2 and 3 (as M_sort's
! demo_swap does), in array element order: whole arrays, sections with
! other lower bounds, expressions, scalars, keyword arguments and
! CHARACTER arrays.
module elemental_subroutine_rank2_m
  implicit none
  integer :: calls = 0
contains
  elemental subroutine swap(a, b)
    integer, intent(inout) :: a, b
    integer :: t
    t = a; a = b; b = t
  end subroutine
  impure elemental subroutine note(x, scale, y)
    real, intent(in) :: x, scale
    real, intent(out) :: y
    calls = calls + 1
    y = x*scale
    write (*, '(i3,f7.1)', advance='no') calls, y
  end subroutine
  elemental subroutine up(s)
    character(len=*), intent(inout) :: s
    s(1:1) = achar(iachar(s(1:1)) - 32)
  end subroutine
end module

program elemental_subroutine_rank2
  use elemental_subroutine_rank2_m
  implicit none
  integer :: a(2, 3), b(0:1, 3), c(2, 2, 2)
  real :: x(2, 2), y(2, 2)
  character(len=3) :: w(2, 2) = reshape(['abc', 'def', 'ghi', 'jkl'], [2, 2])
  integer :: i
  a = reshape([(i, i = 1, 6)], [2, 3])
  b = reshape([(10*i, i = 1, 6)], [2, 3])
  call swap(a, b)
  print *, a
  print *, b
  call swap(a(:, 2:3), b(:, 1:2))
  print *, a
  print *, b
  c = reshape([(i, i = 1, 8)], [2, 2, 2])
  call swap(c(1, :, :), c(2, :, :))
  print *, c
  x = reshape([1., 2., 3., 4.], [2, 2])
  call note(x + 1, 2.0, y)
  print *
  print *, y
  call note(scale=0.5, x=transpose(x), y=y)
  print *
  call up(w)
  print *, w
end program
