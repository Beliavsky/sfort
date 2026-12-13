program p
    implicit none
    type :: t
        character(len=:) :: s
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_comp_deferred_not_alloc.f90:4:9: error: a CHARACTER component of deferred length (len=:) must be ALLOCATABLE or a POINTER
