! SFORT-OPTIONS: --implicit-typing
      FUNCTION ZEROIN(AX0, BX0, F)
      AX = AX0
      BX = BX0
      ZEROIN = AX
      DO 10 I = 1, 50
         XM = 0.5*(AX + BX)
         IF (F(AX)*F(XM) .LE. 0.0) THEN
            BX = XM
         ELSE
            AX = XM
         END IF
   10 CONTINUE
      ZEROIN = 0.5*(AX + BX)
      END

      SUBROUTINE TABLE(G, N)
      DO 20 K = 1, N
         CALL G(K, K*K)
   20 CONTINUE
      END

      FUNCTION FUN(X)
      FUN = X*X - 3.0
      END

      SUBROUTINE SHOW(I, J)
      PRINT *, I, J
      END

      PROGRAM OLD
      EXTERNAL FUN, SHOW
      A = 0.0
      B = 3.0
      PRINT *, ZEROIN(A, B, FUN)
      CALL TABLE(SHOW, 3)
      END
