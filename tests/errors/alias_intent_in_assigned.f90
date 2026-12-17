! SFORT-OPTIONS: -ffixed-form
C     A variable for an INTENT(IN) dummy and for a dummy without INTENT
C     that the procedure assigns: the standard forbids the call, and sfort
C     (which copies the INTENT(IN) argument) would give another result
C     than compiled code.
      PROGRAM AIA
      INTEGER K
      K = 1
      CALL BUMP(K, K)
      PRINT *, K
      END
      SUBROUTINE BUMP(M, L)
      INTEGER M
      INTEGER, INTENT(IN) :: L
      M = M + 1
      M = M + L
      END
! EXPECT-EXIT: 1
! EXPECT-STDERR: alias_intent_in_assigned.f90:9:17: error: "k" is passed to "bump" twice, and argument "m" can change it
