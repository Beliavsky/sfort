program p
  print *, rand()
end program p
! SFORT-OPTIONS: -std=f2018
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_gnu_rand.f90:2:12: error: intrinsic "rand" (a GNU extension; the standard has RANDOM_NUMBER) is not standard Fortran, not allowed with -std=f2018
