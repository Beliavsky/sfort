program p
use iso_c_binding
print *, c_sizeof
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_sizeof_no_call.f90:3:10: error: C_SIZEOF is a function; call it with an argument
