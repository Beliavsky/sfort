! John Burkardt's kmeans_test.f90:131: cluster(1:cluster_num) = 0, where
! cluster(1:point_num) was meant, and HMEANS_01 then tests every
! cluster(i). (Many of his programs read a variable or element never set:
! see code-bugs.md.) A variable must be defined when it is referenced
! (F2018 19.6.6).
program burkardt_partial_init
  implicit none
  integer :: cluster(6), i, bad
  cluster(1:5) = 0
  bad = 0
  do i = 1, 6
    if ( cluster(i) < 0 ) bad = bad + 1
  end do
  print *, bad
end program burkardt_partial_init
