! fftpack (commit 0fffe7c), src/cfftb1.f90:45 (and cfftf1, rfftb1, rfftf1):
! call passb(nac, idot, ip, l1, idl1, ch, ch, ch, c, c, wa(iw)) passes ch
! as cc (INTENT(IN)) and as c1 and c2 (INTENT(OUT)), and c as ch and ch2.
! An entity changed through one dummy must not be referenced through another
! (F2018 15.5.2.13). It is the original FFTPACK's way of reusing work space.
program fftpack_aliasing
  implicit none
  real :: a(4)
  a = 1
  call s(a, a)
  print *, a
contains
  subroutine s(cc, c1)
    real, intent(in) :: cc(4)
    real, intent(out) :: c1(4)
    c1 = 2*cc
  end subroutine s
end program fftpack_aliasing
