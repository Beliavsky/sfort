program p
  implicit none
  real(16) :: q = 1
  complex(8) :: z = (1d0, 2d0)
  print *, z * q
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: real_kind16_complex.f90:5:14: error: COMPLEX kind 16 (quadruple precision) is not supported yet; sfort has COMPLEX kinds 4 and 8
