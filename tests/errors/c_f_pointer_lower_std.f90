program p
  use iso_c_binding
  implicit none
  real, target :: x(4)
  real, pointer :: r(:)
  call c_f_pointer(c_loc(x), r, [4], [0])
end program p
! SFORT-OPTIONS: -std=f2018
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_f_pointer_lower_std.f90:6:38: error: the LOWER argument of C_F_POINTER is Fortran 2023, not allowed with -std=f2018
