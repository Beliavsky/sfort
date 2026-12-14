! M_strings (commit 928e157), example/demo_itri.f90:14: ival64=ival64*10+mod(i+1,10)
! in a loop of 19 passes overflows INTEGER(int64) on the last pass (after the
! last value is printed). An INTEGER result outside the range of its kind is
! not defined.
program m_strings_itri_overflow
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer :: i
  integer(int64) :: ival64
  ival64 = 1
  do i = 1, 19
    ival64 = ival64*10 + mod(i + 1, 10)
  end do
  print *, ival64
end program
