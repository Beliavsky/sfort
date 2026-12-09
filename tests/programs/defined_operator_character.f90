! An intrinsic operator given a meaning for intrinsic types it does not
! apply to: + of CHARACTER values (elemental, and through ONLY).
module add_char_mod
implicit none
private
public :: operator(+)
interface operator(+)
   module procedure plus
end interface operator(+)
contains
elemental function plus(c1,c2) result(c12)
character (len=*),   intent(in) :: c1,c2
character (len=len(c1)+len(c2)) :: c12
c12 = trim(c1) // trim(c2)
end function plus
end module add_char_mod
program xadd_char
use add_char_mod, only: operator(+)
character (len=10) :: words(2)
words(1) = "blue"
words(2) = "green"
print*,"'" // trim(words(1)+words(2)+words(1)) // "'"
print*, words(1) + "x"
end program xadd_char
