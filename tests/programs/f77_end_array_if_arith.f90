! SFORT-OPTIONS: -ffixed-form
C     FORTRAN 77 has no reserved words: an array may be named END
C     (MATH77's DINTA, END(1) = BINIT); and an arithmetic IF may be the
C     statement of a logical IF (MATH77's DIVA, IF (K .EQ. 0) IF (E) 10,
C     20, 30), as only DO, block IF, END and logical IF may not be.
      PROGRAM ENDARR
      DOUBLE PRECISION START(2), END(2), A
      INTEGER K, L
      A = -1D0
      L = 0
      START(1) = 0D0
      END(1) = 2.5D0
      END(2) = END(1) + 1
      K = 3
      IF (K .GT. 0) IF (A) 10, 20, 30
   10 L = L + 1
   20 L = L + 10
   30 L = L + 100
      IF (K .LT. 0) IF (A) 40, 40, 40
      PRINT *, START(1), END(1), END(2), L
   40 CONTINUE
      END
