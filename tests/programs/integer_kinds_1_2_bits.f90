! INTEGER kinds 1 and 2: every INTEGER(1) value through the bit functions;
! generic resolution by kind, functions, components, list-directed READ.
module integer_kinds_1_2_bits_m
  use iso_fortran_env, only: int8, int16
  implicit none
  type rec
    integer(int8) :: b = 3
    integer(int16) :: h(2) = [10_int16, 20_int16]
  end type
  interface show
    module procedure show1, show2, show4
  end interface
contains
  subroutine show1(x)
    integer(int8), intent(in) :: x
    print *, 'int8', x
  end subroutine
  subroutine show2(x)
    integer(int16), intent(in) :: x
    print *, 'int16', x
  end subroutine
  subroutine show4(x)
    integer, intent(in) :: x
    print *, 'int', x
  end subroutine
  integer(int8) function twice(x)
    integer(int8), intent(in) :: x
    twice = 2_int8*x
  end function
  subroutine bump(x)
    integer(int16), intent(inout) :: x(:)
    x = x + 1_int16
  end subroutine
end module

program integer_kinds_1_2_bits
  use integer_kinds_1_2_bits_m
  implicit none
  integer(int8) :: i8v, s, t
  integer(int16) :: h(3), j
  integer :: i, n, cs(12)
  type(rec) :: r
  character(20) :: line
  ! every INTEGER(1) value through the bit functions
  cs = 0
  do i = -128, 127
    s = int(i, int8)
    cs(1) = cs(1) + not(s) + popcnt(s) + poppar(s) + leadz(s) + trailz(s)
    do n = 0, 7
      cs(2) = cs(2) + ishft(s, n) + ishft(s, -n) + ibset(s, n) + ibclr(s, n) + merge(1, 0, btest(s, n))
      cs(3) = cs(3) + shiftl(s, n) + shiftr(s, n) + shifta(s, n) + ishftc(s, n) + ishftc(s, -mod(n, 5), 5)
      cs(4) = cs(4) + ibits(s, n, 8 - n) + maskl(n, int8) + maskr(n, int8)
    end do
    t = int(modulo(i*37 + 11, 256) - 128, int8)
    cs(5) = cs(5) + iand(s, t) + int(ior(s, t)) + int(ieor(s, t)) + merge(1, 0, bge(s, t)) + merge(2, 0, blt(s, t))
    cs(6) = cs(6) + dim(int(s), int(t)) + max(s, t) + min(s, t); cs(6) = cs(6) + mod(s, t + merge(1_int8, 0_int8, t == 0))
    cs(7) = cs(7) + abs(int(max(s, -127_int8), int8)); cs(7) = cs(7) + sign(int(max(s, -127_int8), int8), t)
  end do
  print *, cs(1:7)
  call show(1_int8); call show(2_int16); call show(3)
  i8v = 50
  print *, twice(i8v), kind(twice(i8v))
  h = [1_int16, 2_int16, 3_int16]
  call bump(h)
  print *, h, sum(h), kind(sum(h)), size(h), kind(h(1:2) * 2)
  print *, r%b, r%h, storage_size(r%b), storage_size(r%h)
  line = '  -77  12345'
  read (line, *) i8v, j
  print *, i8v, j
  write (line, '(i4,i7)') i8v, j
  print '(a)', line
  print *, int(z'7f', int8), int(b'1111111', int8), int(-1.9_8, int16), nint(126.6, int8), real(j, 8)
  print *, huge(0_int16) - 1_int16, -huge(0_int8), int(huge(0_int8)) + 1
  print *, [(int(i, int8), i = 1, 5)], count([1_int8, 2_int8] > 1_int8)
  print *, maxloc([3_int8, 9_int8, 2_int8]), findloc([3_int16, 9_int16], 9_int16)
  print *, selected_int_kind(1), selected_int_kind(3), selected_int_kind(5)
end program
