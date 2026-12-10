! --complex-as-real: a COMPLEX array passed to a REAL dummy array as twice
! as many REALs (real and imaginary parts in turn), and a REAL array to a
! COMPLEX dummy as half as many COMPLEX values, as Numerical Recipes'
! realft, four1 and fourn are called; changes come back.
      program complex_as_real
      complex z(3), w(2,2)
      real r(6)
      integer i
      do i = 1, 3
         z(i) = cmplx(i, -i)
      end do
      call scale(z, 6, 10.0)
      print *, z
      w = reshape([(cmplx(i, 0.5*i), i = 1, 4)], [2, 2])
      call scale(w, 8, -1.0)
      print *, w
      print *, total(z, 6)
      r = [1., 2., 3., 4., 5., 6.]
      call conj(r, 3)
      print *, r
      end

      subroutine scale(a, n, f)
      integer n, i
      real a(n), f
      do i = 1, n
         a(i) = a(i)*f + i
      end do
      end

      real function total(a, n)
      integer n
      real a(*)
      total = sum(a(1:n))
      end

      subroutine conj(c, n)
      integer n
      complex c(n)
      c = conjg(c)*2
      end
! SFORT-OPTIONS: --complex-as-real --implicit-typing
