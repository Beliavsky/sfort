! C_F_POINTER with LOWER (Fortran 2023), into an array not yet defined.
program c_pointers_lower
  use iso_c_binding
  implicit none
  real, target :: x(4)
  real, pointer :: r(:)
  call c_f_pointer(c_loc(x), r, [4], [0])

  r = [1,2,3,4]
  print *, lbound(r), x
end program c_pointers_lower
