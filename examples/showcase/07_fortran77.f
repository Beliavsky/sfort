C Title: FORTRAN 77 to free-form Fortran
C Standard: FORTRAN 77 (legacy)
C Fixed source form, implicit typing, a statement function, DATA, an
C arithmetic IF and a computed GO TO: the backend writes free-form
C Fortran with every name declared under IMPLICIT NONE, the array DATA
C initializes (and nothing changes) as a named constant, and the
C arithmetic IF and computed GO TO, with the statements they branch to,
C as IF and SELECT CASE constructs (the statement function it keeps).
      PROGRAM LEGACY
      DIMENSION X(5)
      DATA X /1.0, 4.0, 9.0, 16.0, 25.0/
      F(T) = SQRT(T) + 1.0
      TOTAL = 0.0
      DO 10 I = 1, 5
         TOTAL = TOTAL + F(X(I))
   10 CONTINUE
      WRITE (*, 100) TOTAL
  100 FORMAT (' TOTAL =', F8.3)
      K = 2
      IF (TOTAL - 20.0) 20, 30, 40
   20 WRITE (*, *) 'BELOW 20'
      GO TO 50
   30 WRITE (*, *) 'EXACTLY 20'
      GO TO 50
   40 WRITE (*, *) 'ABOVE 20'
   50 GO TO (60, 70), K
   60 WRITE (*, *) 'FIRST BRANCH'
      STOP
   70 WRITE (*, *) 'SECOND BRANCH'
      END
