! C_F_POINTER to a pointer of another type than the object C_LOC was given
! (gfortran does not check; the standard requires the same type and kind).
program p
  use iso_c_binding
  implicit none
  integer, target :: k = 1
  real, pointer :: r
  call c_f_pointer(c_loc(k), r)
  print *, r
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: c_f_pointer_type.f90:8:3: error: C_F_POINTER: the pointer's type or kind differs from that of the object whose address C_LOC gave
