! An IMPURE ELEMENTAL function may have INTENT(OUT) arguments (only a pure
! function's must be INTENT(IN)), as M_strings's base does: called with
! scalars, and with arrays, whose elements it sets one by one.
module impure_elemental_intent_out_m
  implicit none
  integer :: ncalls = 0
contains
  impure elemental logical function half(x, y)
    integer, intent(in) :: x
    integer, intent(out) :: y
    y = x/2
    half = mod(x, 2) == 0
  end function
  impure elemental integer function bump(n, total)
    integer, intent(in) :: n
    integer, intent(inout) :: total
    ncalls = ncalls + 1
    total = total + n
    bump = ncalls
  end function
end module

program impure_elemental_intent_out
  use impure_elemental_intent_out_m
  implicit none
  integer :: y, i, ys(3), t(2, 2), order(2, 2)
  logical :: l(3)
  print *, half(7, y), y
  do i = 4, 5
    if (half(i, y)) print *, i, y
  end do
  print *, half([2, 5, 8], ys), ys
  l = half([3, 4, 9] + 2, ys)
  print *, l, ys
  print *, count(half(ys*3, ys)), ys
  t = 10
  order = bump(reshape([1, 2, 3, 4], [2, 2]), t)
  print *, order, t
  order = bump(n=1, total=t)
  print *, order, t
end program
