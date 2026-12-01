program p
    implicit none
    b: block
    end block c
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: block_end_name.f90:4:15: error: END BLOCK name "c" does not match the construct
