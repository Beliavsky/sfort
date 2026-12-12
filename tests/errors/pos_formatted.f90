program pos_formatted
  implicit none
  integer :: u
  character(len=3) :: w
  open (newunit=u, file='pos_formatted.txt', access='stream', form='formatted', status='scratch')
  read (u, '(a)', pos=2) w
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: pos_formatted.f90:6:19: error: POS= is supported only in unformatted READ and WRITE statements (not formatted streams yet)
