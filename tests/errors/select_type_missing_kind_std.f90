! SFORT-OPTIONS: -std=f2018
! TYPE IS of a kind sfort lacks: accepted as a branch never taken, but not
! with -std=, as REAL128 is -1, not a kind.
program p
  use, intrinsic :: iso_fortran_env, only: real128
  implicit none
  class(*), allocatable :: x
  x = 1.0
  select type (x)
  type is (real(kind=real128)); print *, 'quad'
  type is (real); print *, x
  end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_type_missing_kind_std.f90:10:22: error: a TYPE IS guard of a kind sfort lacks is not standard Fortran, not allowed with -std=f2018
