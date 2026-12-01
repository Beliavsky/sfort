program p
    implicit none
    block
        exit
    end block
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: block_exit_outside_loop.f90:4:9: error: EXIT outside a DO loop
