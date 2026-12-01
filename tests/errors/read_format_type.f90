program p
    implicit none
    real :: x
    character(len=5) :: s
    s = '12'
    read (s, '(i2)') x
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: read_format_type.f90:6:22: error: the format gives I2 for input item 1, which is REAL
