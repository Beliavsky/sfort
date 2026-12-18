! SFORT-OPTIONS: -ffixed-form
C     The backend declares a dummy argument INTENT(OUT) where the procedure
C     always gives it a whole new value before anything uses it: a
C     statement of the body itself assigns it whole, from an expression
C     not using it, and nothing before that mentions it or may return or
C     jump. Not where an early RETURN may leave it unset (EARLY), it is set
C     only in an IF (SOME), read first (GROW), set from itself (NEXT), set
C     in part (PART), used in a bound (BOUND) or by a statement function
C     (SFN), or the procedure has internal procedures (HOST); not
C     ALLOCATABLE dummies (ALLOC).
C     Those every call changes (a statement of the body sets them, or a
C     part, with no RETURN or GO TO before it) are INTENT(INOUT): GROW,
C     NEXT, PART, BOUND, SFN, HOST and ALLOC's; also where an early RETURN
C     may skip it (EARLY) or it is set only in an IF (SOME), as no call
C     passes them a constant (--intents=all, the default).
      PROGRAM MAIN
      REAL A(3), B(3), S, T, U, V, W
      INTEGER N, K
      CHARACTER*5 C
      N = 3
      A = 2.0
      S = -1.0
      T = -1.0
      U = 1.0
      V = 1.0
      W = 1.0
      K = 2
      CALL FILL(B, N, C, S)
      CALL EARLY(0, T)
      CALL SOME(.FALSE., U)
      CALL GROW(V)
      CALL NEXT(W)
      CALL PART(A)
      CALL BOUND(K, A)
      CALL SFN(T, U)
      CALL HOST(V)
      CALL ALLOC
      PRINT *, B, C, S, T, U, V, W, A, K
      END

      SUBROUTINE FILL(X, N, NAME, TOTAL)
      INTEGER N
      REAL X(N), TOTAL
      CHARACTER*(*) NAME
C     A statement that does not mention them first.
      M = N + 1
      X = REAL(M)
      NAME = 'full'
      TOTAL = SUM(X)
      END

      SUBROUTINE EARLY(N, Y)
      INTEGER N
      REAL Y
      IF (N .LT. 1) RETURN
      Y = 1.0
      END

      SUBROUTINE SOME(L, Y)
      LOGICAL L
      REAL Y
      IF (L) Y = 5.0
      END

      SUBROUTINE GROW(Y)
      REAL Y
      PRINT *, 'GROW', Y
      Y = 3.0
      END

      SUBROUTINE NEXT(Y)
      REAL Y
      Y = Y + 1.0
      END

      SUBROUTINE PART(Y)
      REAL Y(3)
      Y(1) = 9.0
      END

      SUBROUTINE BOUND(K, Y)
      INTEGER K
      REAL Y(K)
      K = 4
      END

      SUBROUTINE SFN(Y, Z)
      REAL Y, Z
      G(Q) = Q + Y
      Z = G(1.0)
      Y = 2.0
      END

      SUBROUTINE HOST(Y)
      REAL Y
      CALL SHOW
      Y = 7.0
      CONTAINS
      SUBROUTINE SHOW
      PRINT *, 'HOST', Y
      END SUBROUTINE
      END

      SUBROUTINE ALLOC
      REAL, ALLOCATABLE :: R(:)
      CALL MAKE(R)
      PRINT *, 'ALLOC', SIZE(R)
      CONTAINS
      SUBROUTINE MAKE(Q)
      REAL, ALLOCATABLE :: Q(:)
      Q = [1.0, 2.0]
      END SUBROUTINE
      END
! EMIT-CONTAINS: character(len=*), intent(out) :: name
! EMIT-CONTAINS: real, intent(out) :: x(n), total
! EMIT-CONTAINS: real, intent(out) :: z
! EMIT-LACKS: real, intent(out) :: y
! EMIT-CONTAINS: real, intent(inout) :: y(3)
! EMIT-CONTAINS: integer, intent(inout) :: k
! EMIT-CONTAINS: real, allocatable, intent(inout) :: q(:)
! EMIT-LACKS: intent(out) :: q
