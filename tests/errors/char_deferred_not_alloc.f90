program p
    implicit none
    character(len=:) :: s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_deferred_not_alloc.f90:3:5: error: a CHARACTER entity of deferred length (len=:) must be ALLOCATABLE or a POINTER
