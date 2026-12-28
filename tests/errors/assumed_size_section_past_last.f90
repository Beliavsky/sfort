! A section of the partial last column of an assumed-size dummy array that
! reaches past the last element of its actual argument (64 elements: V(5,13)
! is the 65th).
program assumed_size_section_past_last
    implicit none
    double precision :: w(65)
    w = 1
    call part(w(2))
contains
    subroutine part(v)
        double precision, intent(in) :: v(5, *)
        print *, sum(v(1:4, 13))
        print *, sum(v(2:5, 13))
    end subroutine part
end program assumed_size_section_past_last
! EXPECT-EXIT: 2
! EXPECT-STDERR: assumed_size_section_past_last.f90:13:22: error: an element of column 13 of dimension 2 of array "v" is past the last of the 64 elements of its actual argument
