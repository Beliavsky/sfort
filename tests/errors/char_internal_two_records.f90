program p
    implicit none
    character(len=10) :: s
    write (s, '(i2, /, i2)') 1, 2
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: char_internal_two_records.f90:4:12: error: an internal WRITE to a CHARACTER scalar can produce only one record
