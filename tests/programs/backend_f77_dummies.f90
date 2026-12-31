! SFORT-OPTIONS: -ffixed-form --procedure-interfaces=none
C     Dummy arguments of FORTRAN 77 units that the Fortran backend must
C     declare under the IMPLICIT NONE it writes: one never used (L of
C     EPSLN in NSWC), one named as an external procedure of the file (KA,
C     with SUBROUTINE KA elsewhere), and one called as a function without
C     a declaration (G), which is a dummy function of its implicit type.
C     A function of the file named as an intrinsic (GAMMA) and referenced
C     without a declaration is the intrinsic, as the standard has it. An
C     EXTERNAL dummy without a type, only passed on (F of PASS, G of MID),
C     is a function when the procedure it reaches calls it as one (H of
C     USEF): the output gives it that type, since under IMPLICIT NONE an
C     EXTERNAL without one is a subroutine. The output is in the .out
C     file: gfortran on Linux takes REAL(4) GAMMA from glibc's tgammaf,
C     whose GAMMA(4.0) is not 6 (RATIO prints 1.00000012, not 1).
      PROGRAM BF77D
      EXTERNAL SQ
      REAL B(3)
      PRINT *, UNUSED(7)
      CALL COPY(2, B)
      PRINT *, B
      CALL TAB(SQ, 3.0, Y)
      PRINT *, Y
      PRINT *, RATIO(4.0)
      CALL PASS(SQ, 2.0, Y)
      PRINT *, Y
      END

      SUBROUTINE PASS(F, X, Y)
      EXTERNAL F
      CALL MID(F, X, Y)
      END

      SUBROUTINE MID(G, X, Y)
      EXTERNAL G
      CALL USEF(G, X, Y)
      END

      SUBROUTINE USEF(H, X, Y)
      Y = H(X)
      END

      FUNCTION UNUSED(L)
      UNUSED = 1.5
      END

      SUBROUTINE COPY(KA, B)
      REAL B(3)
      DO 10 J = 1, 3
         B(J) = J*KA
   10 CONTINUE
      END

      SUBROUTINE KA(N)
      N = 0
      END

      FUNCTION SQ(X)
      SQ = X*X
      END

      SUBROUTINE TAB(G, X, Y)
      Y = G(X) + G(1.0)
      END

      FUNCTION RATIO(A)
      RATIO = GAMMA(A)/6.0
      END

      FUNCTION GAMMA(A)
      GAMMA = -1.0
      END
! EMIT-CONTAINS: integer, intent(in) :: l
! EMIT-CONTAINS: integer, intent(in) :: ka
! EMIT-CONTAINS: real, external :: g
! EMIT-LACKS: external :: gamma
! EMIT-CONTAINS: real :: f
! EMIT-CONTAINS: call pass(sq, sfort_copy2, y)
