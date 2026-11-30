module m
    implicit none
    integer, parameter, public, private :: k = 1
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: access_attr_twice.f90:3:41: error: PUBLIC or PRIVATE is given twice
