program p
    implicit none
    character(len=2) :: s
    s = 'ab'
    print *, iachar(s)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: char_iachar_length.f90:5:14: error: the argument of IACHAR must have length 1
