program p
  implicit type(integer) (i-k)
  i = 1
  print *, i
end program p
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_implicit_type_intrinsic.f90:2:16: error: TYPE(intrinsic-type-spec) is Fortran 2008, not allowed with -std=f2003
