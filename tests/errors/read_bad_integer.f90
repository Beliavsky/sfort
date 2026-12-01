program p
    implicit none
    integer :: a
    character(len=5) :: s
    s = 'x1'
    read (s, *) a
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: read_bad_integer.f90:6:17: error: bad INTEGER value "x1" for input item 1
