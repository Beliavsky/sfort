! An ELEMENTAL subroutine called with CHARACTER array expressions (array
! constructors, a function of an array) as arguments, and an absent
! OPTIONAL argument.
module set_opt_mod
implicit none
contains
elemental subroutine set_optional_character(xx, xdef, xopt)
character(len=*), intent(out)          :: xx
character(len=*), intent(in)           :: xdef
character(len=*), intent(in), optional :: xopt
if (present(xopt)) then
   xx = xopt
else
   xx = xdef
end if
end subroutine set_optional_character

subroutine pick(c, cstats)
character(len=*), intent(out) :: c(:)
character(len=*), intent(in), optional :: cstats(:)
call set_optional_character(c, ["mean", "sd  "], cstats)
end subroutine pick

impure elemental subroutine show(prefix, s)
character(len=*), intent(in) :: prefix, s
character(len=40) :: line
line = prefix // '[' // s // ']'
print '(a)', trim(line)
end subroutine show
end module set_opt_mod

program elemental_call_character_expression
use set_opt_mod
implicit none
character(len=100), allocatable :: c(:)
character(len=5) :: w(3) = ["one  ", "two  ", "three"]
allocate (c(2))
call pick(c)
print '(2(a,1x))', (trim(c(1))), trim(c(2))
call pick(c, ["min", "max"])
print '(2(a,1x))', (trim(c(1))), trim(c(2))
call show('w: ', w)
call show('t: ', w // '!')
call show('c: ', [character(len=3) :: 'a', 'bb', 'ccc'])
end program elemental_call_character_expression
