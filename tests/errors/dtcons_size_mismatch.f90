program p
    implicit none
    type :: t
        integer :: a
    end type t
    type(t) :: x(3)
    x = [t(1), t(2)]
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dtcons_size_mismatch.f90:7:5: error: the array constructor has 2 elements, but "x" has 3
