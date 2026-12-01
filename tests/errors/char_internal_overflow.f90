program p
    implicit none
    character(len=4) :: s
    write (s, '(i6)') 123456
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: char_internal_overflow.f90:4:12: error: the internal WRITE produced 6 characters, more than the length 4 of "s"
