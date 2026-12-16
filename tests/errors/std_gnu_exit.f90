program p
  call exit(3)
end program p
! SFORT-OPTIONS: -std=f2008
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_gnu_exit.f90:2:3: error: intrinsic "exit" (a GNU extension; the standard has STOP) is not standard Fortran, not allowed with -std=f2008
