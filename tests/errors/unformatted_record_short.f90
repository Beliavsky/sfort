program p
    implicit none
    integer :: u, a, b
    open (newunit=u, form='unformatted', status='scratch')
    write (u) 1
    rewind (u)
    read (u) a, b
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: unformatted_record_short.f90:7:17: error: I/O past end of record on unformatted file
