program pos_sequential
  implicit none
  integer :: u, n
  open (newunit=u, status='scratch', form='unformatted')
  write (u) 1, 2
  rewind (u)
  read (u, pos=5) n
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: pos_sequential.f90:7:3: error: POS= is not allowed in a READ on unit -10, which is not connected for stream access
