      program f77loops
      dimension a(3, 4)
      do 10 j = 1, 4
         do 20 i = 1, 3
            a(i, j) = 10 * i + j
   20    continue
   10 continue
      call show(a, 3, 4)
      call show(a, 4, 3)
      print *, isum(5), isum(0)
      end

      subroutine show(a, n, m)
      dimension a(n, m)
      do 100 i = 1, n
         write (*, "(10f6.1)") (a(i, j), j = 1, m)
  100 continue
      end

      integer function isum(n)
      isum = 0
      if (n .le. 0) go to 999
      do 10 k = 1, n
   10 isum = isum + k
  999 return
      end
! SFORT-OPTIONS: --implicit-typing
