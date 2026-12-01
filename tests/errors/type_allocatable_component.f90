program p
    implicit none
    type :: t
        real, allocatable :: v(:)
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_allocatable_component.f90:4:9: error: ALLOCATABLE components are not supported yet
