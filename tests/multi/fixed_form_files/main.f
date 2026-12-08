C     A program in fixed form (.f), calling a subroutine in a .for file and
C     a function in a preprocessed .F file; implicit typing by default.
      PROGRAM MAIN
      USE SHAPES
      DOUBLE PRECISION AREA
      R = 2.0
      CALL REPORT(R, AREA(R))
      N = NSQ(7)
      PRINT *, 'N =', N
      END
