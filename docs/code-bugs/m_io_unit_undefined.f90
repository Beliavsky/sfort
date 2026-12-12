! M_io example/demo_get_next_char.f90 (line 11): the unit FD of the OPEN
! is never given a value (NEWUNIT=fd was probably meant).
program m_io_unit_undefined
  implicit none
  integer :: fd, ios
  open (unit=fd, file='m_io_unit_undefined.txt', status='replace', iostat=ios)
  print *, ios
  close (fd, status='delete', iostat=ios)
end program
