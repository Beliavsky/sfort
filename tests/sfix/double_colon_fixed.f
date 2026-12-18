C SFIX-OPTIONS: --double-colon
C     "::" in fixed form: a declaration whose line would pass column 72
C     keeps its form (ALPHA ... OMEGA), the others get it, once each
C     (X ... T: one statement, though entities of several shapes).
      PROGRAM DCF
      INTEGER I
      REAL ALPHA, BETA, GAMMA1, DELTA, EPSLON, ZETA, ETA, THETA, OMEGA
      DOUBLE PRECISION X, PI, W(3),
     *                 T
      I = 2
      ALPHA = 1.5
      X = I*ALPHA
      PRINT *, X
      END
