! POS= in unformatted READ and WRITE on a stream: positioning past the end
! (the gap reads as zero bytes), reading back over what was written, and
! M_io's get_next_char pattern of buffers of halving size up to the end.
program stream_pos
  implicit none
  integer :: u, ios, i, p, sz
  character(len=1) :: buff(8)
  character(len=4) :: w
  integer :: n(3)
  open (newunit=u, file='stream_pos.bin', access='stream', form='unformatted', status='replace')
  write (u) 'abcdefghijklm'
  write (u, pos=4) 'XY'
  write (u, pos=20) 'end'
  read (u, pos=1) w
  print *, w
  read (u, pos=3) w
  print *, w
  inquire (unit=u, pos=p, size=sz)
  print *, p, sz
  read (u, pos=14) w
  print *, ichar(w(1:1)), w(2:4)
  ! M_io's get_next_char: read buffers of halving size until the end.
  p = 1
  sz = 8
  do
    read (u, iostat=ios, pos=p) buff(1:sz)
    if (ios /= 0) then
      if (sz == 1) exit
      sz = sz / 2
      cycle
    end if
    print '(i3, 1x, *(a))', p, (merge(buff(i), '.', ichar(buff(i)) > 31), i = 1, sz)
    p = p + sz
  end do
  print *, 'ios', ios
  close (u)
  open (newunit=u, file='stream_pos.bin', access='stream', form='unformatted', status='old')
  n = 0
  write (u, pos=1) 1, 2, 3
  read (u, pos=5) n(1:2)
  print *, n
  close (u, status='delete')
end program
