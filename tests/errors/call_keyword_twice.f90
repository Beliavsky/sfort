program p
    implicit none
    integer :: c
    call system_clock(c, count=c)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: call_keyword_twice.f90:4:26: error: argument COUNT is given twice
