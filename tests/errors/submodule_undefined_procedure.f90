module m
interface
  module subroutine s()
  end subroutine s
end interface
end module m
program p
use m
call s()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: submodule_undefined_procedure.f90:3:3: error: separate module procedure "s" is not defined: no submodule (or the module itself) has MODULE PROCEDURE s
