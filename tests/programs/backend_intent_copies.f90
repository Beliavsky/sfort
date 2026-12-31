! SFORT-OPTIONS: -ffixed-form --keep-goto
C     A dummy changed only sometimes (BUMP's K) is INTENT(INOUT) though
C     calls pass it a constant or an expression: those calls pass a copy,
C     a temporary assigned just before the CALL, which takes the CALL's
C     label (a GO TO's target).
      SUBROUTINE BUMP(K, N)
      IF (K .GT. 5) N = N + 1
      IF (K .GT. 50) K = 0
      END
      PROGRAM ICOPY
      N = 0
      K = 0
   10 CALL BUMP(3, N)
      K = K + 1
      IF (K .LT. 3) GO TO 10
      CALL BUMP(K + 4, N)
      IF (N .GT. 0) CALL BUMP(7, N)
      PRINT *, N, K
      END
! EMIT-CONTAINS: integer, intent(inout) :: k, n
! EMIT-CONTAINS: 10 sfort_copy1 = 3
! EMIT-CONTAINS: call bump(sfort_copy1, n)
! EMIT-CONTAINS: sfort_copy2 = k + 4
! EMIT-CONTAINS: sfort_copy3 = 7
