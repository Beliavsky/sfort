! Arguments of elemental intrinsics given by the standard's names (X= of
! SIN, A= and P= of MOD, A1=, A2=, ... of MAX), in any order after those
! given by position; and ASINH, ACOSH and ATANH of COMPLEX (F2008).
program intrinsic_keywords
    implicit none
    real :: a
    complex :: z = (0.5, 0.25)
    complex(8) :: w(3) = [(0.5d0, 0.25d0), (2d0, 1d0), (0.1d0, 0.2d0)]
    a = sin(x=0.5)
    print *, a, max(a1=1, a2=3, a3=2), mod(a=7, p=3), modulo(p=3, a=-7), sqrt(x=4.0)
    print *, atan(y=1.0, x=2.0), atan(x=1.0), atan2(x=2.0, y=1.0), sign(b=-1.0, a=2.0)
    print *, index(substring='lo', string='hello'), index('hello', 'l', back=.true.), scan(set='l', string='hello')
    print *, int(a=2.7, kind=8), real(a=3, kind=8), cmplx(1.0, y=2.0), ishft(i=1, shift=3), ibits(9, pos=0, len=2)
    print *, asinh(z), acosh(z), atanh(z), acosh(x=1.6703)
    print *, asinh(w(1)), acosh(w(2)), atanh(w(3))
end program intrinsic_keywords
