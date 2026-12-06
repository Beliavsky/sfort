! BOZ literal constants (F90/F2003): DATA values and arguments of INT, REAL, DBLE and CMPLX
program t
integer, parameter :: ik = 8, p = int(z'ff'), q = 2*int(o'7')
real, parameter :: rp = real(z'3f800000')
integer :: i, j, k, m(3), n, a(2,2)
integer(8) :: i8, j8
real :: r
real(8) :: d
complex :: c
complex(8) :: c8
data i, j, k /z'ff', b'101', o'17'/
data m /3*Z"7FFFFFFF"/
data i8 /z'FFFFFFFFFFFFFFFF'/
data j8 /Z'123456789ABCDEF0'/
data n /z'ffffffff'/, a(1,1), a(2,1), a(1,2), a(2,2) / B'1', O"2", z'3', 4/
print *, i, j, k, m, i8, j8, n, a
print *, p, q, rp
print *, int(z'ff'), int(b'101'), int(o'17'), int(z'ffffffff'), int(z'ffffffffff',8), int(z'1ffffffff')
print *, int(o'777', ik), int(z'ff', kind=8), int(z'fffffffffffffffffffffffffffffffff')
r = real(z'3f800000'); d = real(z'3FF0000000000000', 8)
print *, r, d, dble(z'4000000000000000'), real(z'40490fdb', kind=4)
c = cmplx(z'3f800000', z'40000000'); c8 = cmplx(z'3FF0000000000000', z'4000000000000000', 8)
print *, c, c8, cmplx(z'40400000'), cmplx(z'3f800000', 2.5), cmplx(1, z'40400000')
print *, real(z'1'), dble(z'1'), real(z'ff3f800000')
print *, real(z'3f800000', 8), dble(z'3f800000'), cmplx(z'3f800000', kind=8)
print *, real(z'7f800000'), real(z'ff800000'), -real(z'80000000')
print *, int(z'80000000'), int(z'8000000000000000', 8), int(b'11111111111111111111111111111111')
do i = 1, 2
  print *, i + int(z'10'), real(z'3f800000')*i
end do
end program
