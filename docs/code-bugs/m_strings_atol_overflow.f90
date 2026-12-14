! M_strings (commit 928e157), src/M_strings.F90:13765, in atol:
! val = 10*val + ichar(c)-48 adds ichar(c) before subtracting 48, so the
! last digit of '9223372036854775807' overflows INTEGER(int64) although the
! value fits (bench/test_atoi.f90; its '9223372036854775808' overflows too).
program m_strings_atol_overflow
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  character(len=*), parameter :: string = '9223372036854775807'
  integer(int64) :: val
  integer :: j
  val = 0
  do j = 1, len(string)
    val = 10*val + ichar(string(j:j)) - 48
  end do
  print *, val
end program
