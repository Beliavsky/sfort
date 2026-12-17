! SFORT-OPTIONS: -ffixed-form
C     Scalars that EQUIVALENCE makes second names of another variable or
C     array element of the same type (MATH77's DIVA: EQUIVALENCE (KEXIT,
C     IOP17), (TPS1, TEMPA(1))) are written by the Fortran backend as
C     associate names around the executable part, without the EQUIVALENCE.
      SUBROUTINE STEP(N)
      INTEGER N, IOPT(5), KEXIT, I
      DOUBLE PRECISION TEMPA(3), TPS1, TPS2
      CHARACTER FMTIM(2)*7, FMTR*7
      EQUIVALENCE (KEXIT, IOPT(4)), (TPS1, TEMPA(1))
      EQUIVALENCE (TEMPA(2), TPS2), (FMTIM(1), FMTR)
      DO 10 I = 1, 5
         IOPT(I) = I*N
   10 CONTINUE
      TPS1 = 1.5D0
      TPS2 = 2.5D0
      TEMPA(3) = TPS1 + TPS2
      FMTR = '(I5)'
      FMTIM(2) = '(A)'
      IF (KEXIT .GT. 10) GO TO 20
      PRINT *, 'KEXIT', KEXIT
   20 PRINT *, TEMPA, IOPT
      WRITE (*, FMTIM(1)) KEXIT
      END
      PROGRAM EQ3
      CALL STEP(2)
      CALL STEP(3)
      END
C EMIT-CONTAINS: associate (kexit => iopt(4), tps1 => tempa(1), tps2 => tempa(2), fmtr => fmtim(1))
C EMIT-CONTAINS: end associate
C EMIT-LACKS: equivalence
