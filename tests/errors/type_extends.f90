program p
    implicit none
    type, extends(base) :: t
        real :: x
    end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_extends.f90:3:5: error: "base" is not a derived type
