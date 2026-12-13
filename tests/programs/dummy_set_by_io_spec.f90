! Dummies without INTENT set only by I/O specifiers (NEWUNIT=, INQUIRE's
! OPENED=, IOSTAT=, IOMSG=, SIZE=) are passed back (M_strings' demo_notabs).
program dummy_set_by_io_spec
  implicit none
  integer :: lun, ios, n
  logical :: there
  character(len=10) :: line
  character(len=40) :: msg
  call makefile(lun)
  read (lun, '(a)', iostat=ios) line
  print *, ios, trim(line)
  call ask(lun, there)
  print *, there
  call bad(lun, ios, msg)
  print *, ios /= 0
  call readsize(lun, n)
  print *, n
contains
  subroutine makefile(lun)
    integer :: lun
    open (newunit=lun, status='scratch')
    write (lun, '(a)') 'hello'
    write (lun, '(a)') 'abc'
    rewind (lun)
  end subroutine
  subroutine ask(u, op)
    integer :: u
    logical :: op
    inquire (unit=u, opened=op)
  end subroutine
  subroutine bad(u, st, m)
    integer :: u, st
    character(len=*) :: m
    integer :: k
    read (u, *, iostat=st, iomsg=m) k
  end subroutine
  subroutine readsize(u, sz)
    integer :: u, sz
    character(len=10) :: buf
    integer :: k2
    rewind (u)
    read (u, '(a)', advance='no', size=sz, iostat=k2) buf
  end subroutine
end program
