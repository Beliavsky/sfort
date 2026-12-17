! SFORT-OPTIONS: -ffixed-form
C     The backend writes a COMMON block that every unit lays out alike as
C     a module, common_NAME, declaring its objects by the first unit's
C     names; each unit USEs it, renaming them to its own names. A block
C     laid out differently in two units (/MIXED/), one with an object in
C     EQUIVALENCE (/EQV/) and one BLOCK DATA initializes (/INIT/) stay
C     COMMON.
      PROGRAM MAIN
      IMPLICIT DOUBLE PRECISION (A-H, O-Z)
      DIMENSION W(4)
      COMMON /STATE/ X, W, N
      COMMON /MIXED/ R(2)
      COMMON /EQV/ E1, E2
      COMMON /INIT/ K0, K1
      COMMON /TALLY/ NCALL
      SAVE /TALLY/
      X = 1.5D0
      N = 3
      NCALL = 0
      DO 10 I = 1, 4
         W(I) = I
   10 CONTINUE
      R(1) = 1.0D0
      R(2) = 2.0D0
      E1 = 4.0D0
      E2 = 5.0D0
      CALL STEP(2.0D0)
      CALL STEP(3.0D0)
      CALL SHOW
      CALL MIX
      CALL EQ
      PRINT *, 'X, W, N', X, W, N
      PRINT *, 'R', R
      PRINT *, 'K0, K1', K0, K1
      PRINT *, 'NCALL', NCALL
      CALL INNER
      CONTAINS
      SUBROUTINE INNER
      PRINT *, 'INNER', N + NCALL
      END SUBROUTINE
      END

      SUBROUTINE STEP(S)
      DOUBLE PRECISION S, Y, V(4)
      INTEGER M, NC
      COMMON /STATE/ Y, V, M
      COMMON /TALLY/ NC
      Y = Y*S
      V(M) = V(M) + S
      NC = NC + 1
      END

      SUBROUTINE SHOW
      IMPLICIT DOUBLE PRECISION (A-H, O-Z)
      COMMON /STATE/ X, W(4), N
      PRINT *, 'SHOW', X, SUM(W), N
      END

C     /MIXED/ as two scalars here, not an array: it stays COMMON.
      SUBROUTINE MIX
      DOUBLE PRECISION Q1, Q2
      COMMON /MIXED/ Q1, Q2
      PRINT *, 'MIX', Q1 + Q2
      END

      SUBROUTINE EQ
      DOUBLE PRECISION A, B, C(2)
      COMMON /EQV/ A, B
      EQUIVALENCE (A, C(1))
      PRINT *, 'EQ', C
      END

      BLOCK DATA SETUP
      COMMON /INIT/ K0, K1
      DATA K0, K1 /7, 8/
      END
! EMIT-CONTAINS: module common_state
! EMIT-CONTAINS: real(kind=real64) :: w(4)
! EMIT-CONTAINS: use common_state, only: x, w, n
! EMIT-CONTAINS: use common_state, only: y => x, v => w, m => n
! EMIT-CONTAINS: use common_tally, only: nc => ncall
! EMIT-CONTAINS: common /mixed/ r
! EMIT-CONTAINS: common /eqv/ a, b
! EMIT-CONTAINS: common /init/ k0, k1
! EMIT-CONTAINS: common /mixed/ q1, q2
! EMIT-LACKS: module common_mixed
! EMIT-LACKS: module common_eqv
! EMIT-LACKS: common /state/
