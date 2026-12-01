program p
    implicit none
    integer :: v(3)
    v = 1
    where (v > 0)
        where (v > 1)
            v = 0
        end where
    end where
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: arrayf_where_nested.f90:6:9: error: nested WHERE constructs are not supported yet
