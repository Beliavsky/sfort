program p
use iso_c_binding
print *, c_associated(c_null_ptr)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_null_ptr_value.f90:3:10: error: C_ASSOCIATED: C pointers (C_PTR, C_LOC, C_F_POINTER, ...) are not supported yet
