! INTEGER kinds 1 and 2: INTEGER*1 and *2, DATA, CLASS(*) and SELECT TYPE,
! TRANSFER, unformatted I/O, arithmetic, and a value too large to read.
program integer_kinds_1_2_io
  implicit none
  integer*1 :: a
  integer*2 :: b(2)
  integer(kind=selected_int_kind(2)) :: c
  integer(1), parameter :: p = -5
  integer(2) :: d(3)
  class(*), allocatable :: u
  integer(1) :: bytes(4)
  integer :: ios
  character(8) :: txt
  data d /1, 2, 3/
  a = 7; b = [-300_2, 300_2]; c = p
  print *, a, b, c, p, d, kind(a), kind(b), kind(c)
  u = 9_1
  select type (u)
  type is (integer(1))
    print *, 'integer(1)', u
  type is (integer)
    print *, 'integer', u
  end select
  bytes = transfer(258, bytes)
  print *, bytes, transfer(bytes, 0)
  d = int(z'7FFF', 2) - [0_2, 1_2, 2_2]
  print *, d, int(a, 2) * 1000_2
  open (10, status='scratch', form='unformatted')
  write (10) a, b, d
  rewind (10)
  a = 0; b = 0; d = 0
  read (10) a, b, d
  print *, a, b, d
  close (10)
  print *, iachar('A') + a, char(65_1 + a), achar(a + 60_1)
  print *, a == 7, a < 8_1, b(1) /= b(2), a + 0.5, a * 1_8, kind(a * 1_8), kind(a + 0.5)
  a = -8
  print *, a / 3_1, mod(a, 3_1), modulo(a, 3_1), a**2, 2_1**6, -a
  txt = '  12'
  read (txt, *, iostat=ios) a
  print *, a, ios
  txt = '  300'
  read (txt, *, iostat=ios) a
  print *, ios /= 0
end program
