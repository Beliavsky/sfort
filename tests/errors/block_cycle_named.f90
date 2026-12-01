program p
    implicit none
    integer :: i
    do i = 1, 2
        b: block
            cycle b
        end block b
    end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: block_cycle_named.f90:6:13: error: CYCLE "b" needs a DO construct of that name
