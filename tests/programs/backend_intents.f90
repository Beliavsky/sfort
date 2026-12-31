! SFORT-OPTIONS: -ffixed-form
C     A dummy changed only sometimes (FILL's V, in a loop that leaves
C     V(1); SETERR's IERR, set only on an error) is declared INTENT(INOUT)
C     when no call of the file passes it a value that cannot be changed;
C     so are BUMP's N, though a call passes it a constant, and STEP's K,
C     passed the variable of a DO loop running there: those calls pass
C     copies in temporaries. FILL is then PURE.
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
! EMIT-CONTAINS: pure subroutine fill(v, n)
! EMIT-CONTAINS: real, intent(inout) :: v(n)
! EMIT-CONTAINS: integer, intent(inout) :: ierr
! EMIT-CONTAINS: integer, intent(inout) :: n
! EMIT-CONTAINS: integer, intent(inout) :: k
! EMIT-CONTAINS: sfort_copy1 = 0
! EMIT-CONTAINS: call bump(sfort_copy1)
! EMIT-CONTAINS: sfort_copy2 = i
! EMIT-CONTAINS: call step(sfort_copy2)
