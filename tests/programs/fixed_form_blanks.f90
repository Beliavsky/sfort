! SFORT-OPTIONS: -ffixed-form
C     Blanks are not significant in fixed form: in a REAL constant between
C     its exponent letter or sign and the digits, also across a continuation
C     line (NSWC's PLEM and QUAD), and between the letters of an operator
C     and its closing point (SCHUR's L .EQ .NA).
      PROGRAM FB
      REAL X, Y
      INTEGER L, NA
      X = 2.0
      Y = X*(1.0+7.39624629362938E-
     * 3)+0.5E 01
      L = 3
      NA = 3
      IF (L .EQ .NA) PRINT *, 'EQUAL'
      IF (L .NE .NA .OR .X .GT. 1.0) PRINT *, 'OR'
      PRINT *, Y
      END
