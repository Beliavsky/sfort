program p
use iso_c_binding
print *, c_sizeof(1, 2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_sizeof_two_args.f90:3:10: error: C_SIZEOF requires 1 argument, X
