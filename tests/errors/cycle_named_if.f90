program p
    implicit none
    integer :: i
    do i = 1, 2
        a: if (i > 0) then
            cycle a
        end if a
    end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: cycle_named_if.f90:6:13: error: CYCLE "a" needs a DO construct of that name
