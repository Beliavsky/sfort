! SFORT-OPTIONS: -ffixed-form
C     The backend declares an external procedure PURE where it may be:
C     its dummies have INTENT (a function's all IN), it saves nothing (DATA
C     that becomes named constants is fine), defines no COMMON variable,
C     does no external I/O and calls only pure procedures. POLY and SCALE
C     are; NOISY prints, TWICE calls it, COUNT changes COMMON, APPLY has a
C     dummy procedure, TALLY keeps a saved total.
      PROGRAM PURES
      REAL POLY, TWICE, V(3)
      EXTERNAL SQ
      COMMON /N/ K
      K = 0
      V = 2
      PRINT *, POLY(2.0), TWICE(1.0)
      CALL SCALE(V(2), 3, 2.0)
      CALL COUNT
      CALL APPLY(SQ, V(1))
      CALL TALLY(1.0)
      CALL TALLY(2.0)
      PRINT *, V, K
      END
      REAL FUNCTION POLY(X)
      DATA A0, A1 /1.0, 0.5/
      POLY = A0 + A1*X
      END
      SUBROUTINE SCALE(V, N, F)
      V = POLY(V)*F*N
      END
      REAL FUNCTION NOISY(X)
      PRINT *, 'NOISY'
      NOISY = X
      END
      REAL FUNCTION TWICE(X)
      REAL NOISY
      TWICE = 2*NOISY(X)
      END
      SUBROUTINE COUNT
      COMMON /N/ K
      K = K + 1
      END
      SUBROUTINE APPLY(F, X)
      EXTERNAL F
      CALL F(X)
      END
      SUBROUTINE SQ(X)
      X = X*X
      END
      SUBROUTINE TALLY(X)
      SAVE T
      DATA T /0.0/
      T = T + X
      PRINT *, T
      END
! EMIT-CONTAINS: pure function poly(x) result(poly_res)
! EMIT-CONTAINS: pure subroutine scale(v, n, f)
! EMIT-CONTAINS: pure subroutine sq(x)
! EMIT-LACKS: pure real function noisy
! EMIT-LACKS: pure real function twice
! EMIT-LACKS: pure subroutine count
! EMIT-CONTAINS: pure subroutine apply(f, x)
! EMIT-LACKS: pure subroutine tally
