program p
    implicit none
    character(len=3) :: s
    s = 'abc'
    print *, s == 3
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: char_compare_mismatch.f90:5:16: error: cannot compare CHARACTER with INTEGER(4)
