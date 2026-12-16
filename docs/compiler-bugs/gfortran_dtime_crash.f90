! gfortran's extension DTIME (function or subroutine) gives user and system
! CPU times since its last reference. A program built by gfortran 17
! (20261129, MinGW-w64) stops with SIGSEGV in DTIME; gfortran 16.2 prints
! T T T.
program gfortran_dtime_crash
  implicit none
  real :: ta(2), d
  d = dtime(ta)
  print *, d >= 0, ta(1) >= 0, ta(2) >= 0
end program gfortran_dtime_crash
