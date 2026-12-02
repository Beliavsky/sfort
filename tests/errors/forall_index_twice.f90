program p
    implicit none
    integer :: a(3, 3)
    forall (i = 1:3, i = 1:3) a(i, i) = 0
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: forall_index_twice.f90:4:22: error: FORALL index "i" is given twice
