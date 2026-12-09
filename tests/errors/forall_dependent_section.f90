program p
    implicit none
    integer :: i, a(3, 3) = 1
    forall (i = 2:3) a(:, i) = a(:, i - 1) + 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: forall_dependent_section.f90:4:22: error: a FORALL assignment whose right side or mask reads elements of its target that other index values assign is only supported yet for an element of an array of intrinsic type, such as a(i) = a(i - 1)
