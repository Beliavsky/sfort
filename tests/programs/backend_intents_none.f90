! SFORT-OPTIONS: -ffixed-form --intents=none
C     --intents=none: no INTENT is added, so nothing is PURE here.
      PROGRAM INTS
      REAL V(3)
      INTEGER IERR
      IERR = 0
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
      DO 10 I = 1, N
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
! EMIT-LACKS: intent(
! EMIT-LACKS: pure subroutine
