program p
use, intrinsic :: iso_fortran_env
end program p
! SFORT-OPTIONS: -std=f95
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_intrinsic_module.f90:2:1: error: intrinsic module ISO_FORTRAN_ENV is Fortran 2003, not allowed with -std=f95
