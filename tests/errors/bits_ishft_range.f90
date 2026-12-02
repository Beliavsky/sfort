program p
    implicit none
    integer :: i = 1, s = 33
    print *, ishft(i, s)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: bits_ishft_range.f90:4:14: error: the SHIFT argument of ISHFT is 33, outside -32 to 32
