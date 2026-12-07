module m
interface
  module subroutine s()
  end subroutine s
end interface
end module m
submodule (m) impl
integer :: hidden = 3
contains
  module procedure s
    print *, hidden
  end procedure s
end submodule impl
program p
use m
call s()
print *, hidden
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: submodule_private.f90:17:10: error: undeclared variable "hidden" ("hidden" is PRIVATE in module "m") (sfort assumes IMPLICIT NONE; run with --implicit-typing to allow implicit typing)
