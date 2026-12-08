program p
use iso_c_binding
type(c_ptr) :: q
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_ptr_type.f90:3:1: error: C_PTR: C pointers (C_PTR, C_LOC, C_F_POINTER, ...) are not supported yet
