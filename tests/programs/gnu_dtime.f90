! gfortran's extension DTIME: CPU times since its last reference. The
! expected output is in gnu_dtime.out: programs built by gfortran 17 stop in
! DTIME with SIGSEGV on Windows (see docs/compiler-bugs.md); 16.2 gives it.
! BACKEND-SKIP: gfortran 17's DTIME stops with SIGSEGV on Windows
program gnu_dtime
  implicit none
  real :: ta(2), d, e, x
  integer :: i
  d = dtime(ta)
  print *, d >= 0, ta(1) >= 0, ta(2) >= 0, abs(d - (ta(1) + ta(2))) < 1e-6
  x = 0
  do i = 1, 1000000
    x = x + sqrt(real(i))
  end do
  call dtime(ta, e)
  print *, e >= 0, x > 0
end program gnu_dtime
