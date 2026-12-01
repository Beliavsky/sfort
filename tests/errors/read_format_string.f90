program p
    implicit none
    integer :: a
    character(len=5) :: s
    s = '12'
    read (s, '("x", i2)') a
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: read_format_string.f90:6:27: error: a character string in a format cannot be used for input
