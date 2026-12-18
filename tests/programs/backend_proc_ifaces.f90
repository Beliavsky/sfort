! SFORT-OPTIONS: -ffixed-form
C     A dummy procedure the file passes only its own procedures, all with
C     the same characteristics, is declared PROCEDURE(name) with an
C     abstract interface made from them (in the module of procedures,
C     named for the types): F of TOTAL (SQ, CUBE), G of PASS (SQ, through
C     WRAP), S of APPLY. TOTAL, PASS and APPLY can then be PURE. U of
C     TWICE, passed SHOW (which keeps its argument) and BUMP (which changes
C     it), keeps EXTERNAL: no one interface fits both.
      PROGRAM PIF
      EXTERNAL SQ, CUBE, SCALE2, SHOW, BUMP
      DOUBLE PRECISION SQ, CUBE, TOTAL, X
      REAL WRAP, Y
      PRINT *, TOTAL(SQ, 3), TOTAL(CUBE, 2), WRAP(4)
      X = 2.0D0
      CALL APPLY(SCALE2, X)
      PRINT *, X
      Y = 1.0
      CALL TWICE(SHOW, Y)
      CALL TWICE(BUMP, Y)
      PRINT *, Y
      END
      DOUBLE PRECISION FUNCTION SQ(X)
      DOUBLE PRECISION X
      SQ = X*X
      END
      DOUBLE PRECISION FUNCTION CUBE(X)
      DOUBLE PRECISION X
      CUBE = X**3
      END
      DOUBLE PRECISION FUNCTION TOTAL(F, N)
      DOUBLE PRECISION F
      EXTERNAL F
      TOTAL = 0
      DO 10 I = 1, N
         TOTAL = TOTAL + F(DBLE(I))
   10 CONTINUE
      END
      REAL FUNCTION WRAP(N)
      DOUBLE PRECISION SQ, PASS
      EXTERNAL SQ
      WRAP = REAL(PASS(SQ, N))
      END
      DOUBLE PRECISION FUNCTION PASS(G, N)
      DOUBLE PRECISION G, TOTAL
      EXTERNAL G
      PASS = TOTAL(G, N)
      END
      SUBROUTINE SCALE2(V)
      DOUBLE PRECISION V
      V = 2*V
      END
      SUBROUTINE APPLY(S, X)
      DOUBLE PRECISION X
      EXTERNAL S
      CALL S(X)
      END
      SUBROUTINE SHOW(V)
      PRINT *, V
      END
      SUBROUTINE BUMP(V)
      V = V + 1
      END
      SUBROUTINE TWICE(U, V)
      EXTERNAL U
      CALL U(V)
      CALL U(V)
      END
! EMIT-CONTAINS: abstract interface
! EMIT-CONTAINS: pure double precision function dp_fn_dp(x)
! EMIT-CONTAINS: procedure(dp_fn_dp) :: f
! EMIT-CONTAINS: procedure(dp_fn_dp) :: g
! EMIT-CONTAINS: procedure(sub_dp) :: s
! EMIT-CONTAINS: pure double precision function total(f, n)
! EMIT-CONTAINS: pure double precision function pass(g, n)
! EMIT-CONTAINS: pure subroutine apply(s, x)
! EMIT-LACKS: procedure(sub_real) :: u
