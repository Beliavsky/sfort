program p
    implicit none
    private
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: access_in_program.f90:3:5: error: PUBLIC and PRIVATE statements are only allowed in a module, before CONTAINS
