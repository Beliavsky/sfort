C     MATH77's DERF (derf.f:168) calls DERFSP(FIRST, U, Y, Y, XMAX), which
C     assigns both its third and fourth dummies (SQEPS and XBIG): Y is
C     changed through two dummies at once.
      PROGRAM DERFAL
      DOUBLE PRECISION U, Y, XMAX
      CALL DERFSP(U, Y, Y, XMAX)
      PRINT *, Y
      END
      SUBROUTINE DERFSP(EPS3, SQEPS, XBIG, XMAX)
      DOUBLE PRECISION EPS3, SQEPS, XBIG, XMAX
      EPS3 = 1.0D-16
      SQEPS = 1.0D-8
      XBIG = 6.0D0
      XMAX = 26.0D0
      END
