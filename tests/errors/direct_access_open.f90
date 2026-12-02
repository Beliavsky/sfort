program p
    implicit none
    integer :: u
    open (newunit=u, file='d.bin', access='direct', recl=4, form='unformatted', status='scratch')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: direct_access_open.f90:4:58: error: RECL= is not supported in OPEN yet
