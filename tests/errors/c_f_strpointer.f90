program p
  use iso_c_binding
  implicit none
  character(len=4), target :: s = 'abcd'
  character(len=:), pointer :: q
  call c_f_strpointer(s, q)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: c_f_strpointer.f90:6:3: error: C_F_STRPOINTER (Fortran 2023) is not supported yet
