program p
    implicit none
    type, extends(base) :: t
        real :: x
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_extends.f90:3:18: error: type extension (EXTENDS) is not supported yet
