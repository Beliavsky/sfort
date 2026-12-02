program p
use m
print *, k
end program p
module m
integer :: k = 3
end module m
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_module_after_program.f90:5:1: error: modules must come before the main program
