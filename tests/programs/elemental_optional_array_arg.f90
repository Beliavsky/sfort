! An OPTIONAL dummy array of the caller passed to an elemental function's
! OPTIONAL argument in an array expression: absent, each element's
! argument is absent; present, each gets its element.
module m
implicit none
contains
elemental logical function and2(xx, yy) result(tf)
logical, intent(in), optional :: xx, yy
tf = .true.
if (present(xx)) tf = tf .and. xx
if (present(yy)) tf = tf .and. yy
end function and2
subroutine show(years, xgood)
integer, intent(in) :: years(:)
logical, intent(in), optional :: xgood(:)
logical, allocatable :: xmask(:)
xmask = and2(years == 2001, xgood)
print *, xmask
print *, count(and2(years > 2000, xgood))
end subroutine show
end module m
program elemental_optional_array_arg
use m
call show([2000, 2001, 2001, 2002])
call show([2000, 2001, 2001, 2002], [.true., .false., .true., .true.])
end program elemental_optional_array_arg
