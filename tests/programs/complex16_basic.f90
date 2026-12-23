! COMPLEX(16) (kind 16 is valid for COMPLEX as for REAL): arithmetic,
! conversions, components, PARAMETERs, arrays, reductions, MATMUL,
! list-directed and formatted output and input.
program complex16_basic
implicit none
type ty
  complex(16) :: c(2)
  complex(16) :: s = (1, 2)
end type
complex(16), parameter :: k = (0.6703_16, 0.2457_16)
complex(16) :: a(3), b(3), z
type(ty) :: t
complex(8) :: d
a = [(1.0_16, 2.0_16), (3.0_16, 4.0_16), (5.0_16, 6.0_16)]
b = a*2 + k
print *, a(2)
print *, b
write (*, '(2f12.5)') b(1)
write (*, '(*(es30.20))') a
z = sqrt(a(1)) + conjg(a(2)) - acosh(k)
print *, z
t%c = a(1:2)
print *, t%c, t%s
d = z
print *, d, cmplx(z, kind=8), kind(z), sum(a), product(a(1:2))
print *, dot_product(a, b), abs(a), real(a), aimag(a)
print *, k
end program complex16_basic
