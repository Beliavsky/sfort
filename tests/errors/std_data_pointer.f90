program p
  integer, target, save :: t = 1
  integer, pointer :: q
  data q / t /
  print *, q
end program p
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_data_pointer.f90:4:8: error: a pointer in DATA is Fortran 2008, not allowed with -std=f2003
