C     NSWC's DCFACT: one variable passed for an argument CDIVID defines and
C     for one it reads (F2018 15.5.2.13). Compiled code gives the intended
C     result, as CDIVID reads BR and BI before it defines CR and CI; sfort
C     rejects the call, since the dummies have INTENT.
      PROGRAM ALIAS
      DOUBLE PRECISION PR, PI
      PR = 3.D0
      PI = 4.D0
      CALL CDIVID(1.D0, 0.D0, PR, PI, PR, PI)
      PRINT '(2F8.4)', PR, PI
      END
      SUBROUTINE CDIVID(AR, AI, BR, BI, CR, CI)
      DOUBLE PRECISION, INTENT(IN) :: AR, AI, BR, BI
      DOUBLE PRECISION, INTENT(INOUT) :: CR, CI
      DOUBLE PRECISION D, T
      T = BI/BR
      D = BR + T*BI
      CR = (AR + AI*T)/D
      CI = (AI - AR*T)/D
      END
