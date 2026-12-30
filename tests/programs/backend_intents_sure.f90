! SFORT-OPTIONS: -ffixed-form --intents=sure
C     --intents=sure: no INTENT for a dummy changed only sometimes.
      PROGRAM INTS
      REAL V(3)
      INTEGER IERR
      IERR = 0
      V(1) = -1.0
      CALL FILL(V, 3)
      CALL SETERR(-1.0, IERR)
      CALL BUMP(0)
      DO 10 I = 1, 2
         CALL STEP(I)
   10 CONTINUE
      PRINT *, V, IERR
      END
      SUBROUTINE FILL(V, N)
      REAL V(N)
      DO 10 I = 2, N
         V(I) = I
   10 CONTINUE
      END
      SUBROUTINE SETERR(X, IERR)
      IF (X .LT. 0) IERR = 1
      END
      SUBROUTINE BUMP(N)
      IF (N .GT. 0) N = N - 1
      END
      SUBROUTINE STEP(K)
      IF (K .GT. 5) K = 5
      END
! EMIT-LACKS: intent(inout) :: v(n)
! EMIT-LACKS: pure subroutine fill
! EMIT-CONTAINS: real, intent(in) :: x
