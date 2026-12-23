! -Wmaybe-uninitialized: a variable no path sets before its use (with
! --check: running it stops at that use); one set in
! both branches of an IF, or by READ, is not reported.
program warn_uninitialized
  implicit none
  integer :: k, j, m
  character(8) :: s = '42'
  if (len(s) > 3) then
    k = 1
  else
    k = 2
  end if
  read (s, *) m
  print *, k + m + j
end program warn_uninitialized
! SFORT-OPTIONS: --check -Wmaybe-uninitialized
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_uninitialized.f90:14:20: warning: "j" is used uninitialized [-Wmaybe-uninitialized]
