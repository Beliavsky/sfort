program p
    implicit none
    integer, parameter, public :: k = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: access_attr_in_program.f90:3:39: error: PUBLIC and PRIVATE attributes are only allowed in a module
