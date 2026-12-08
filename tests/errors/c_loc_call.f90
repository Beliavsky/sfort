program p
use iso_c_binding
real, target :: x
print *, c_associated(c_loc(x))
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_loc_call.f90:4:10: error: C_ASSOCIATED: C pointers (C_PTR, C_LOC, C_F_POINTER, ...) are not supported yet
