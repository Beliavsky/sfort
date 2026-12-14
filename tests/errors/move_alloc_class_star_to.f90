! MOVE_ALLOC from a CLASS(*) scalar needs a CLASS(*) TO.
program move_alloc_class_star_to
  class(*), allocatable :: u
  integer, allocatable :: b
  u = 1
  call move_alloc(u, b)
end program move_alloc_class_star_to
! EXPECT-EXIT: 1
! EXPECT-STDERR: move_alloc_class_star_to.f90:6:22: error: the TO argument of MOVE_ALLOC must be CLASS(*), since FROM is
