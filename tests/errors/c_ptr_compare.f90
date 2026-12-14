program p
  use iso_c_binding
  implicit none
  integer, target :: k = 1
  type(c_ptr) :: a, b
  a = c_loc(k)
  b = a
  if (a == b) print *, 'same'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_ptr_compare.f90:8:9: error: values of TYPE(c_ptr) cannot be compared; C_ASSOCIATED compares them
