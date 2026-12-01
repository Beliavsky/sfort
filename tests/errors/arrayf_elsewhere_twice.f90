program p
    implicit none
    integer :: v(3)
    v = 1
    where (v > 0)
        v = 2
    elsewhere
        v = 3
    elsewhere (v > 5)
        v = 4
    end where
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: arrayf_elsewhere_twice.f90:9:5: error: ELSEWHERE after a plain ELSEWHERE
