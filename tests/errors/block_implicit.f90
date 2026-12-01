program p
    implicit none
    block
        implicit none
    end block
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: block_implicit.f90:4:9: error: IMPLICIT statements are not allowed in a BLOCK
