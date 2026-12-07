program p
    implicit none
    integer :: v(3)
    v = 1
    where (v > 0)
        print *, v
    end where
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: arrayf_where_statement.f90:6:9: error: only assignments and WHERE constructs can appear in a WHERE construct
