! -Wmaybe-uninitialized: big is set only on some paths through the loop
! (none if n < 1); total is set before the loop.
program warn_maybe_uninitialized
  implicit none
  real :: a(3) = [1.0, -2.0, 3.0], total, big
  integer :: i, n
  n = 3
  total = 0
  do i = 1, n
    if (a(i) > 0) big = a(i)
    total = total + a(i)
  end do
  print *, total, big
end program warn_maybe_uninitialized
! SFORT-OPTIONS: -Wmaybe-uninitialized
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_maybe_uninitialized.f90:13:19: warning: "big" may be used uninitialized [-Wmaybe-uninitialized]
