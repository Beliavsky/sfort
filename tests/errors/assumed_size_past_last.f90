! An element of the partial last column of an assumed-size dummy array
! past the last element of its actual argument: W(2) of a W(65) passed to
! V(5,*) gives 64 elements, so V(5,13), the 65th, is not one of them.
program assumed_size_past_last
    implicit none
    double precision :: w(65)
    w = 1
    call last(w(2), 13)
contains
    subroutine last(v, n)
        double precision, intent(in) :: v(5, *)
        integer, intent(in) :: n
        print *, v(4, n)
        print *, v(5, n)
    end subroutine last
end program assumed_size_past_last
! EXPECT-EXIT: 2
! EXPECT-STDERR: assumed_size_past_last.f90:14:18: error: an element of column 13 of dimension 2 of array "v" is past the last of the 64 elements of its actual argument
