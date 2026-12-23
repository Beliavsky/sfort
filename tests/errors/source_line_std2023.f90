! SOURCE_LINE is Fortran 2028: with -std=f2023, ISO_FORTRAN_ENV has none.
program source_line_std2023
  use, intrinsic :: iso_fortran_env, only: source_line
  implicit none
  print *, source_line()
end program source_line_std2023
! SFORT-OPTIONS: -std=f2023
! EXPECT-EXIT: 1
! EXPECT-STDERR: source_line_std2023.f90:3:44: error: module "iso_fortran_env" has no entity named "source_line"
