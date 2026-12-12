! INQUIRE with NAMED=, ENCODING=, ASYNCHRONOUS=, PENDING= and NEXTREC=, by
! unit and by file, for formatted and stream files and one that does not
! exist (as M_io's print_inquire asks).
program inquire_more_specs
  implicit none
  integer :: u, v, nr, ios
  logical :: named, pending
  character(len=20) :: encoding, asynchronous
  open (newunit=u, file='inquire_more_a.txt', status='replace')
  open (newunit=v, file='inquire_more_b.bin', form='unformatted', access='stream', status='replace')
  call show_unit(u)
  call show_unit(v)
  call show_unit(6)
  nr = -7
  inquire (file='inquire_more_a.txt', named=named, encoding=encoding, asynchronous=asynchronous, pending=pending, &
           nextrec=nr, iostat=ios)
  print *, 'file', named, ' ', trim(encoding), ' ', trim(asynchronous), pending, nr, ios
  nr = -7
  inquire (file='no_such_file.txt', named=named, encoding=encoding, asynchronous=asynchronous, nextrec=nr)
  print *, 'none', named, ' ', trim(encoding), ' ', trim(asynchronous), nr
  close (u, status='delete')
  close (v, status='delete')
contains
  subroutine show_unit(w)
    integer, intent(in) :: w
    nr = -7
    inquire (unit=w, named=named, encoding=encoding, asynchronous=asynchronous, pending=pending, nextrec=nr)
    print *, 'unit', named, ' ', trim(encoding), ' ', trim(asynchronous), pending, nr
  end subroutine
end program
