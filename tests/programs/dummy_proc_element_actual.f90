! SFORT-OPTIONS: -ffixed-form
C     An array element passed through a dummy procedure with an implicit
C     interface: the procedure called may take it as an array that starts
C     there (MATH77's DNLAFB: CALL DCALCR(N, P, X, NF, V(R1)) for
C     RVEC(NDATA), or DCALCA's PHI(NDATA, NB)) or as a scalar, copied in
C     and back out.
      PROGRAM PA2
      EXTERNAL CALCR, SETONE, CALCA
      DOUBLE PRECISION X(2), V(10)
      INTEGER I
      X(1) = 1D0
      X(2) = 2D0
      DO 5 I = 1, 10
         V(I) = 0D0
    5 CONTINUE
      CALL DRIVE(3, 2, X, CALCR, V)
      CALL DRIVE(3, 2, X, SETONE, V)
      PRINT *, V(1:7)
      CALL DRIVE(3, 2, X, CALCA, V)
      PRINT *, V(1:10)
      END
      SUBROUTINE DRIVE(N, P, X, CALCR, V)
      EXTERNAL CALCR
      INTEGER N, P, NF
      DOUBLE PRECISION X(P), V(10)
      NF = 1
      CALL CALCR(N, P, X, NF, V(4))
      END
      SUBROUTINE CALCR(NDATA, NC, C, NCOUNT, RVEC)
      INTEGER NDATA, NC, NCOUNT, I
      DOUBLE PRECISION C(NC), RVEC(NDATA)
      DO 10 I = 1, NDATA
         RVEC(I) = C(1) + I*C(2)
   10 CONTINUE
      END
      SUBROUTINE CALCA(NDATA, NB, C, NCOUNT, PHI)
      INTEGER NDATA, NB, NCOUNT, I, J
      DOUBLE PRECISION C(NB), PHI(NDATA, NB)
      DO 20 J = 1, NB
      DO 20 I = 1, NDATA
         PHI(I, J) = 10*I + J
   20 CONTINUE
      END
      SUBROUTINE SETONE(NDATA, NC, C, NCOUNT, R)
      INTEGER NDATA, NC, NCOUNT
      DOUBLE PRECISION C(NC), R
      R = R + 100D0
      END
