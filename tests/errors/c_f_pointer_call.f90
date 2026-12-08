program p
use iso_c_binding, only: c_f_pointer
real, pointer :: r
call c_f_pointer(q, r)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_f_pointer_call.f90:4:1: error: C_F_POINTER: C pointers (C_PTR, C_LOC, C_F_POINTER, ...) are not supported yet
