module m
    implicit none
    integer, parameter, public :: k = 1
    private :: k
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: access_both.f90:4:16: error: "k" is declared both PUBLIC and PRIVATE
