program p
    implicit none
    write (5, *) 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: write_unit_five.f90:3:12: error: cannot write to unit 5, which is standard input
