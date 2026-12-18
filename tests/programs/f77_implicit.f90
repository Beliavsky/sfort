! IMPLICIT statements (F77): IMPLICIT DOUBLE PRECISION (A-H, O-Z), INTEGER*8
! (K), LOGICAL (L); letters not listed keep the default rule; internal
! procedures use the host's; an external procedure has its own.
      program f77_implicit
      implicit double precision (a-h, o-z), integer*8 (k)
      implicit logical (l)
      x = 1.0d0 / 3.0d0
      kbig = 2**40_8
      i = 7
      lok = x > 0.3d0
      print *, x, kbig, i, lok, kind(x), kind(kbig), kind(i), kind(lok)
      print *, hyp(3.0d0, 4.0d0), next(i)
      call show(x)
      contains
      double precision function hyp(a, b)
      hyp = sqrt(a*a + b*b)
      end function hyp
      function next(n)
      next = n + 1
      end function next
      subroutine show(y)
      z = y * 3
      print *, z, kind(z)
      end subroutine show
      end program f77_implicit
      subroutine ext(q)
      implicit real (q)
      print *, q
      end subroutine ext
! EMIT-CONTAINS: real(kind=real64) :: x
! EMIT-CONTAINS: integer(kind=int64) :: kbig
! EMIT-LACKS: real(8)
! EMIT-LACKS: integer(4)
! EMIT-CONTAINS: real(kind=real64), intent(in) :: y
! EMIT-CONTAINS: real(kind=real64), intent(in) :: a, b
! EMIT-CONTAINS: real(kind=real64) :: z
