      program f77style
      parameter (n = 4, m = 3)
      dimension a(n, m), v(10), w(m)
      integer idx(5)
      do j = 1, m
         do i = 1, n
            a(i, j) = 10 * i + j
         end do
      end do
      call prmat(a, n, m)
      call scale(a, n * m, 0.5)
      call prmat(a, n, m)
      do i = 1, 10
         v(i) = i
      end do
      print *, sumv(v, 10), sumv(v(4), 3), sumall(v, 5)
      call colsum(a, n, m, w)
      print *, w
      call iota(idx, 5)
      print *, idx
      call zero(v(6), 5)
      print *, v
      end

      subroutine prmat(a, n, m)
      dimension a(n, m)
      do i = 1, n
         print '(10f7.1)', (a(i, j), j = 1, m)
      end do
      end

      subroutine scale(x, n, f)
      dimension x(n)
      do i = 1, n
         x(i) = x(i) * f
      end do
      end

      function sumv(x, n)
      dimension x(n)
      sumv = 0
      do i = 1, n
         sumv = sumv + x(i)
      end do
      end

      real function sumall(x, k)
      real x(*)
      integer k
      sumall = 0.0
      do i = 1, k
         sumall = sumall + x(i)
      end do
      end

      subroutine colsum(a, n, m, s)
      dimension a(n, *), s(m)
      do j = 1, m
         s(j) = 0
         do i = 1, n
            s(j) = s(j) + a(i, j)
         end do
      end do
      end

      subroutine iota(k, n)
      integer k(0:n-1)
      do i = 0, n - 1
         k(i) = i * i
      end do
      end

      subroutine zero(x, n)
      dimension x(n)
      do i = 1, n
         x(i) = 0
      end do
      end
! SFORT-OPTIONS: --implicit-typing
