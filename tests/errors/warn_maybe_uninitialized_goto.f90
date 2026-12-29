! -Wmaybe-uninitialized through branches to labels: GO TO, computed GO TO,
! an arithmetic IF, END= and ERR=. a is skipped by a forward GO TO; t is set
! only after its use in a loop made by a backward GO TO; c by no arm of the
! arithmetic IF going to 30; v is not set on the END= branch of READ. Not
! reported: b, w, k and s are set on every path to their uses, ios is set
! also on the ERR= branch, and r is set before the loop.
program warn_maybe_uninitialized_goto
  implicit none
  real :: a, b, c, t, s, r, v, w
  integer :: i, n, k, ios, u
  n = 3
  if (n > 5) go to 10
  a = 1
10 b = 2
  if (n > 5) go to 20
  b = 3
20 print *, a, b
  i = 0
  r = 0
30 i = i + 1
  if (i > 1) r = r + t
  t = real(i)
  if (i < n) go to 30
  print *, r
  if (r - 3) 40, 50, 60
40 c = -1
  go to 70
50 c = 0
  go to 70
60 continue
70 print *, c
  open (newunit=u, status='scratch')
  write (u, *) 1.5
  rewind (u)
  read (u, *, end=80) v
  print *, v
80 print *, v
  close (u)
  k = 2
  go to (90, 100) k
  w = 5
  go to 110
90 w = 1
  go to 110
100 w = 2
110 print *, w
  s = 1
  if (n > 0) go to 120
  s = 2
120 print *, s
  open (newunit=u, file='no_such_dir_xyz/x.txt', status='old', iostat=ios, err=130)
  print *, 'opened'
130 print *, ios > 0
end program warn_maybe_uninitialized_goto
! SFORT-OPTIONS: -Wmaybe-uninitialized
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_maybe_uninitialized_goto.f90:17:13: warning: "a" may be used uninitialized [-Wmaybe-uninitialized]
! (Then:)
! warn_maybe_uninitialized_goto.f90:21:22: warning: "t" may be used uninitialized [-Wmaybe-uninitialized]
! warn_maybe_uninitialized_goto.f90:31:13: warning: "c" may be used uninitialized [-Wmaybe-uninitialized]
! warn_maybe_uninitialized_goto.f90:37:13: warning: "v" may be used uninitialized [-Wmaybe-uninitialized]
