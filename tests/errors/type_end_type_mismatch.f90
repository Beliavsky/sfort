program p
    implicit none
    type :: t
        real :: x
    end type u
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_end_type_mismatch.f90:5:14: error: END TYPE name "u" does not match "t"
