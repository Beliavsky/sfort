program p
    implicit none
    type :: point
        real :: x, y = 0
    end type point
    type(point) :: a
    a = point(1.0)
    print *, a + 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_struct_in_expression.f90:8:14: error: the structure "a" cannot be used here; refer to one of its components
