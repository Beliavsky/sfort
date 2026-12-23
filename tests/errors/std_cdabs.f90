program p
  implicit none
  complex(8) :: z = (3, 4)
  print *, cdabs(z)
end program p
! SFORT-OPTIONS: -std=f2018
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_cdabs.f90:4:12: error: intrinsic "cdabs" (a GNU extension; the standard has ABS) is not standard Fortran, not allowed with -std=f2018
