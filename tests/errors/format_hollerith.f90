program p
    implicit none
    print 10
10  format (5hhello)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_hollerith.f90:4:13: error: Hollerith constants (nH...) in a FORMAT are supported only in fixed form; use a quoted string
