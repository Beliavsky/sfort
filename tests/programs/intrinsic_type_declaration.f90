! A type declaration naming an elemental intrinsic the unit calls, as in
! FORTRAN 77 programs ("LOGICAL btest"): the name stays the intrinsic,
! also when the program has an external function of that name (as
! Numerical Recipes' erf), which only EXTERNAL selects.
      program intrinsic_type_declaration
      logical btest
      integer ibset, i, k
      real sqrt, dim
      k = 0
      do i = 0, 3
         if (btest(10, i)) k = ibset(k, i + 4)
      end do
      print *, k, sqrt(2.0)
      print *, dim(5.0, 3.0)
      call other()
      end

      subroutine other()
      real dim
      external dim
      print *, dim(5.0, 3.0)
      end

      real function dim(x, y)
      real x, y
      dim = 99.0
      end
! SFORT-OPTIONS: --implicit-typing
