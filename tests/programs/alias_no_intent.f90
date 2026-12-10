! Arguments without INTENT naming one variable twice, as FORTRAN 77 programs
! pass them: an element the procedure only reads beside the whole array it
! changes, and one array as both input and output.
      program alias_no_intent
      real r(2,2), a(3)
      integer i
      r = reshape([1., 2., 3., 4.], [2, 2])
      call scale(r, 2, r(2,2))
      print *, r
      a = [1., 2., 3.]
      call shift(a, a, 3)
      print *, a
      end

      subroutine scale(r, n, f)
      integer n, i, j
      real r(n,n), f, g
      g = f
      do j = 1, n
         do i = 1, n
            r(i,j) = r(i,j)*g
         end do
      end do
      end

      subroutine shift(x, y, n)
      integer n, j
      real x(n), y(n)
      do j = n, 2, -1
         y(j) = x(j) + x(j-1)
      end do
      end
! SFORT-OPTIONS: --implicit-typing
