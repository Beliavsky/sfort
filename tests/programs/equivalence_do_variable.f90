! SFORT-OPTIONS: -ffixed-form
C     DO and implied-DO variables that EQUIVALENCE shares storage with, in
C     COMMON (MATH77's MESS: DO LBUF = ... with IVAR laid over /CMESSI/) or
C     not: the loop's values are those of the shared storage, also after
C     the loop and after leaving it early.
      PROGRAM EQ4
      INTEGER LBUF, K, IV(2), J, A(3)
      COMMON /B/ LBUF, K
      EQUIVALENCE (IV(1), LBUF), (J, A(2))
      A(1) = 0
      DO 10 LBUF = 1, 3
         K = LBUF * 2
         PRINT *, LBUF, K, IV
   10 CONTINUE
      PRINT *, LBUF
      DO 20 J = 5, 7
         A(1) = A(1) + J
   20 CONTINUE
      PRINT *, J, A(1), A(2)
      PRINT *, (IV(LBUF), LBUF = 1, 2), LBUF
      DO 30 LBUF = 1, 10
         IF (LBUF .EQ. 4) GO TO 40
   30 CONTINUE
   40 PRINT *, LBUF
      END
