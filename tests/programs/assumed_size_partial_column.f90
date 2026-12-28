! An assumed-size dummy array whose actual argument is an array element: its
! elements are those of the actual from that element on (F2018 15.5.2.11),
! which may end inside a column. SLATEC's DBINT4 passes W(2,1) of a W(5,13)
! to DBNFAC's W(NROWW,*), which reads W(1,13), element 62 of the 65.
program assumed_size_partial_column
    implicit none
    double precision :: w(65)
    integer :: i
    w = [(dble(i), i = 1, 65)]
    call last(w(2), 13, 1)
    call last(w(2), 13, 4)
    call columns(w(2))
    call onward(w(2))
contains
    subroutine last(v, n, row)
        double precision, intent(in) :: v(5, *)
        integer, intent(in) :: n, row
        print *, v(row, n)
    end subroutine last
    subroutine columns(v)
        double precision, intent(in) :: v(5, *)
        print *, sum(v(1:4, 13)), v(:, 12)
        print *, size(v(2:3, 13)), maxval(v(4, 11:13))
    end subroutine columns
    subroutine onward(v)
        double precision, intent(inout) :: v(5, *)
        v(4, 13) = -1
        call last(v, 13, 4)
    end subroutine onward
end program assumed_size_partial_column
