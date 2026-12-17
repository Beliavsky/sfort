! Input and output of REAL(16) values: structures with REAL(16)
! components, unformatted stream files, NAMELIST, and list-directed input
! (with an exponent beyond the range of REAL(8)).
program real_kind16_io
  implicit none
  integer, parameter :: qp = 16
  type :: t
    integer :: i = 1
    real(qp) :: x = 0.1_qp
  end type
  type(t) :: a, b(2)
  real(qp) :: v(3), w(3), s, r
  namelist /nl/ s, v
  integer :: u
  v = [1, 2, 3] / 7.0_qp
  s = -v(2)
  print *, a
  b(2)%x = 2
  write (*, '(i3, f8.4)') b
  open (newunit=u, file='real_kind16_io.bin', form='unformatted', access='stream', status='replace')
  write (u) s, v
  close (u)
  open (newunit=u, file='real_kind16_io.bin', form='unformatted', access='stream', status='old')
  read (u) r, w
  close (u, status='delete')
  print *, r == s, all(w == v)
  write (*, nl)
  read (*, *) r, w(1:2)
  print *, r, w
  print *, bessel_jn(2, s), bessel_yn(1, -s)
  u = 64
  print *, u, storage_size(v), storage_size(s)/8
end program
