! A type declaration naming an elemental intrinsic the unit calls, as in
! FORTRAN 77 programs ("LOGICAL btest"): the name stays the intrinsic.
      program intrinsic_type_declaration
      logical btest
      integer ibset, i, k
      real sqrt
      k = 0
      do i = 0, 3
         if (btest(10, i)) k = ibset(k, i + 4)
      end do
      print *, k, sqrt(2.0)
      end
! SFORT-OPTIONS: --implicit-typing
