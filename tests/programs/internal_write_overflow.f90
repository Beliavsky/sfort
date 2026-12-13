! An internal WRITE whose record is longer than its variable, or that
! produces more records than the internal file has, sets IOSTAT= (gfortran's
! IOSTAT_EOR and IOSTAT_END) and IOMSG=; ERR= is not taken for these. The
! variable is undefined afterwards, so only the codes are printed.
program internal_write_overflow
  use, intrinsic :: iso_fortran_env, only: iostat_eor, iostat_end
  implicit none
  character(len=5) :: s, a(2)
  character(len=60) :: msg
  integer :: ios
  write (s, '(a)', iostat=ios, iomsg=msg) 'abcdefgh'
  print *, ios == iostat_eor, ios, trim(msg)
  write (s, '(i3,i3)', iostat=ios) 12, 345
  print *, ios
  write (s, '(a/a)', iostat=ios, iomsg=msg) 'ab', 'cd'
  print *, ios == iostat_end, ios, trim(msg)
  write (s, *, iostat=ios) 123456789
  print *, ios
  write (s, '(i2)', iostat=ios) 7
  print *, ios, '[', s, ']'
  write (s(2:4), '(i3)', iostat=ios) 7890
  print *, ios
  write (a(2), '(i6)', iostat=ios) 7
  print *, ios
  write (a, '(a)', iostat=ios, iomsg=msg) 'ab', 'cd', 'ef'
  print *, ios, trim(msg)
  write (a, '(a)', iostat=ios, iomsg=msg) 'abcdef'
  print *, ios, trim(msg)
  write (a, '(a)', iostat=ios) 'ab', 'cd'
  print *, ios, '[', a(1), '][', a(2), ']'
end program internal_write_overflow
