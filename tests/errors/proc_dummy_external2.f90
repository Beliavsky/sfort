module m
implicit none
contains
subroutine s(f)
external f
call f()
end subroutine s
end module m
program p
use m
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: proc_dummy_external2.f90:5:10: error: dummy procedure "f" needs an explicit interface: declare it with PROCEDURE(interface) or in an interface block (implicit interfaces are not supported yet)
