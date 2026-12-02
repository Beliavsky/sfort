program p
    implicit none
    integer :: i = 1
    integer(8) :: j = 2
    print *, iand(i, j)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: bits_kinds_differ.f90:5:14: error: the arguments of IAND must have the same kind
