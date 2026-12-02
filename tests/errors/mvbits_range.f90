program p
    implicit none
    integer :: to = 0, topos = 30
    call mvbits(15, 0, 4, to, topos)
    print *, to
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: mvbits_range.f90:4:5: error: the TOPOS and LEN arguments of MVBITS are 30 and 4; they must be at least 0, with their sum at most 32
