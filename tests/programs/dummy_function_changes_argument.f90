! A function called through a dummy procedure (an implicit interface, which
! has no body to tell) may change its argument, as Numerical Recipes' ran0
! changes idum when xran calls it through func: the argument is passed
! back. So is one changed by a function the procedure calls (ran1 in
! gasdev).
      program dummy_function_changes_argument
      real next, twice
      external next
      call use(next)
      print *, twice()
      end

      subroutine use(func)
      real func, x
      integer idum, i
      external func
      idum = 1
      do i = 1, 3
         x = func(idum)
         print *, idum, x
      end do
      end

      real function next(idum)
      integer idum
      idum = idum*3 + 1
      next = idum/2.0
      end

      real function twice()
      integer k
      real next2
      k = 5
      twice = next2(k)
      twice = twice + k
      end

      real function next2(k)
      integer k
      real next
      next2 = next(k)
      end
! SFORT-OPTIONS: --implicit-typing
