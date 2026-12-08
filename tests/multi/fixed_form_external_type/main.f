C     A program in fixed form (.f), calling a subroutine in a .for file and
C     a function in a .F file, which returns DOUBLE PRECISION but is called
C     with its implicit type, REAL: gfortran cannot tell, sfort can.
      PROGRAM MAIN
      USE SHAPES
      R = 2.0
      CALL REPORT(R, AREA(R))
      N = NSQ(7)
      PRINT *, 'N =', N
      END
