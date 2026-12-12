! An IMPURE ELEMENTAL function may have INTENT(OUT) arguments (only a pure
! function's must be INTENT(IN)), as M_strings's base does (called here with
! scalars).
module impure_elemental_intent_out_m
  implicit none
contains
  impure elemental logical function half(x, y)
    integer, intent(in) :: x
    integer, intent(out) :: y
    y = x/2
    half = mod(x, 2) == 0
  end function
end module

program impure_elemental_intent_out
  use impure_elemental_intent_out_m
  implicit none
  integer :: y, i
  print *, half(7, y), y
  do i = 4, 5
    if (half(i, y)) print *, i, y
  end do
end program
