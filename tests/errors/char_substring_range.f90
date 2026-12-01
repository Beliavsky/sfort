program p
    implicit none
    character(len=5) :: s
    integer :: k
    s = 'hello'
    k = 7
    print *, s(2:k)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: char_substring_range.f90:7:18: error: substring (2:7) is outside "s", which has length 5
