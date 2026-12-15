! SFORT-OPTIONS: -std=f2018
! BACKTRACE is a gfortran extension, not standard Fortran.
program backtrace_std
  implicit none
  call backtrace
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: backtrace_std.f90:5:3: error: the subroutine BACKTRACE is not standard Fortran, not allowed with -std=f2018
