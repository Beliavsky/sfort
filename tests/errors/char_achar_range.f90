program p
    implicit none
    integer :: k
    k = 300
    print *, achar(k)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: char_achar_range.f90:5:14: error: the argument of ACHAR, 300, is not a character code from 0 to 255
