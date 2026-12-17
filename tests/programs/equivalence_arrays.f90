! SFORT-OPTIONS: -ffixed-form
C     EQUIVALENCE of arrays with each other: pieces given values by DATA
C     and read through the whole (as NSWC's ASJY), an array and a scalar
C     over elements, and a local array over the end of another.
      PROGRAM EQA
      CALL S(1)
      CALL S(2)
      CALL T
      END
      SUBROUTINE S(K)
      INTEGER K, I, J
      REAL ALFA(3,4), ALFA1(3,2), ALFA2(3,2), A3(2), X
      EQUIVALENCE (ALFA(1,1), ALFA1(1,1)), (ALFA(1,3), ALFA2(1,1))
      EQUIVALENCE (ALFA(2,2), A3(1)), (X, ALFA(3,4))
      DATA ALFA1 /1., 2., 3., 4., 5., 6./
      DATA ALFA2(1,1), ALFA2(2,1), ALFA2(3,1) /7., 8., 9./
      DATA (ALFA2(I,2), I=1,3) /10., 11., 12./
      PRINT '(12F5.1)', ((ALFA(I,J), I=1,3), J=1,4)
      PRINT '(3F5.1)', A3, X
      IF (K .EQ. 1) THEN
         ALFA(1,1) = -1.
         A3(2) = -6.
         X = -12.
      END IF
      END
      SUBROUTINE T
      INTEGER I, IA(6), IB(3)
      EQUIVALENCE (IA(4), IB(1))
      DO I = 1, 6
         IA(I) = I*I
      END DO
      IB(2) = 0
      PRINT '(6I4)', IA
      PRINT '(3I4)', IB
      END
C EMIT-CONTAINS: equivalence (alfa(1, 1), alfa1(1, 1)), (alfa(1, 3), alfa2(1, 1))
