! SFORT-OPTIONS: -std=f2018
! RETURN in a main program is not standard Fortran.
program return_main_program_std
  print *, 1
  return
end program return_main_program_std
! EXPECT-EXIT: 1
! EXPECT-STDERR: return_main_program_std.f90:5:3: error: RETURN in a main program is not standard Fortran, not allowed with -std=f2018
