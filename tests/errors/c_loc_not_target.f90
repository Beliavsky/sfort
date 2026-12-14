program p
  use iso_c_binding
  implicit none
  integer :: k = 1
  type(c_ptr) :: q
  q = c_loc(k)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_loc_not_target.f90:6:13: error: the argument of C_LOC must have the TARGET or POINTER attribute
