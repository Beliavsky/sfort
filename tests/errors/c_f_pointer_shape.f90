program p
  use iso_c_binding
  implicit none
  real, target :: x(4)
  real, pointer :: r(:)
  call c_f_pointer(c_loc(x), r)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_f_pointer_shape.f90:6:30: error: C_F_POINTER needs the SHAPE argument for the array pointer "r"
