program p
    implicit none
    class(*) :: x
    print *, 'no'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: any_local_plain.f90:3:17: error: CLASS(*) "x" must be a dummy argument, ALLOCATABLE or a POINTER
