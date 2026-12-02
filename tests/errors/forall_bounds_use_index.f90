program p
    implicit none
    integer :: a(3, 3)
    forall (i = 1:3, j = 1:i) a(i, j) = 0
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: forall_bounds_use_index.f90:4:22: error: the bounds of FORALL index "j" cannot use the index "i" of the same FORALL
