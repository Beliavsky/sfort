! Arrays in COMMON blocks, as in FORTRAN 77 programs: the shape in the
! declaration or in the COMMON statement, named and blank COMMON, bounds
! other than 1, a block saved with SAVE /name/.
      program common_arrays
      integer nmax, km
      parameter (nmax=3, km=4)
      integer kount, i, j
      real xp(km), yp(nmax,km), z(0:2)
      common /path/ kount, xp, yp
      common z
      kount = 0
      do i = 1, km
         call store(real(i))
      end do
      print *, kount
      print *, xp
      print *, ((yp(i,j), j=1,km), i=1,nmax)
      call setz
      print *, z
      call count()
      call count()
      end

      subroutine store(x)
      integer nmax, km
      parameter (nmax=3, km=4)
      real x
      integer kount, i
      common /path/ kount, xp(km), yp(nmax,km)
      save /path/
      kount = kount + 1
      xp(kount) = x
      do i = 1, nmax
         yp(i,kount) = 10*x + i
      end do
      end

      subroutine setz
      real z
      dimension z(0:2)
      common z
      z(0) = -1
      z(2) = 5
      z(1) = z(0) + z(2)
      end

      subroutine count()
      integer kount
      common /path/ kount
      print *, 'kount', kount
      end
! SFORT-OPTIONS: --implicit-typing
