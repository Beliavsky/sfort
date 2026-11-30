module m
    implicit none
    public :: nothing
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: access_unknown_name.f90:3:15: error: "nothing" in a PUBLIC statement is not an entity of module "m"
