! SFORT-OPTIONS: -ffixed-form --procedure-interfaces=none
C     --procedure-interfaces=none: dummy procedures keep EXTERNAL (and
C     TOTAL, with one, cannot be PURE).
      PROGRAM PNON
      EXTERNAL SQ
      DOUBLE PRECISION SQ, TOTAL
      PRINT *, TOTAL(SQ, 3)
      END
      DOUBLE PRECISION FUNCTION SQ(X)
      DOUBLE PRECISION X
      SQ = X*X
      END
      DOUBLE PRECISION FUNCTION TOTAL(F, N)
      DOUBLE PRECISION F
      EXTERNAL F
      TOTAL = 0
      DO 10 I = 1, N
         TOTAL = TOTAL + F(DBLE(I))
   10 CONTINUE
      END
! EMIT-LACKS: abstract interface
! EMIT-LACKS: pure double precision function total
