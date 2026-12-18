! SFORT-OPTIONS: -ffixed-form
C     The backend writes a COMMON block that every unit lays out alike as
C     a module, common_NAME, declaring its objects by the first unit's
C     names; each unit USEs it, renaming them to its own names. Shapes and
C     CHARACTER lengths may be named constants (the module has their
C     values), and the values BLOCK DATA gives become the module's
C     initializers. A block laid out differently in two units (/MIXED/),
C     one with an object in EQUIVALENCE (/EQV/), one of a unit copied as
C     written (/SPLIT/, in TWICE) and the other block of a BLOCK DATA unit
C     that initializes /SPLIT/ (/PAIR/) stay COMMON.
      PROGRAM MAIN
      IMPLICIT DOUBLE PRECISION (A-H, O-Z)
      PARAMETER (NW = 4)
      DIMENSION W(NW)
      CHARACTER*6 TAG, NAMES(2)
      COMMON /STATE/ X, W, N
      COMMON /MIXED/ R(2)
      COMMON /EQV/ E1, E2
      COMMON /INIT/ K0, K1, KV(3)
      COMMON /TALLY/ NCALL
      COMMON /LABELS/ TAG, NAMES
      COMMON /PAIR/ P1, P2
      COMMON /SPLIT/ S1, S2
      SAVE /TALLY/
      X = 1.5D0
      N = 3
      NCALL = 0
      DO 10 I = 1, NW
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
      CALL TWICE
      PRINT *, 'X, W, N', X, W, N
      PRINT *, 'R', R
      PRINT *, 'K0, K1, KV', K0, K1, KV
      PRINT *, 'NCALL', NCALL
      PRINT *, 'TAG ', TAG, ' NAMES ', NAMES
      PRINT *, 'PAIR', P1 + P2, ' SPLIT', S1 - S2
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
      CHARACTER LABEL*6, LIST(2)*6
      COMMON /STATE/ X, W(4), N
      COMMON /LABELS/ LABEL, LIST
      PRINT *, 'SHOW', X, SUM(W), N
      LABEL = 'shown'
      LIST(2) = 'second'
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

C     (An interface body, which the backend copies as written.)
      SUBROUTINE TWICE
      DOUBLE PRECISION T1, T2
      COMMON /SPLIT/ T1, T2
      INTERFACE
         SUBROUTINE EQ
         END SUBROUTINE
      END INTERFACE
      T1 = 2*T1
      END

      BLOCK DATA SETUP
      PARAMETER (L = 3)
      CHARACTER*6 TAG, NAMES(2)
      COMMON /INIT/ K0, K1, KV(L)
      COMMON /LABELS/ TAG, NAMES
      DATA K0, K1 /7, 8/
      DATA KV /3*5/
      DATA TAG, NAMES /'start', 'one', 'two'/
      END

      BLOCK DATA VALUES
      DOUBLE PRECISION S1, S2, P1, P2
      COMMON /SPLIT/ S1, S2
      COMMON /PAIR/ P1, P2
      DATA S1, S2, P1, P2 /4.0D0, 5.0D0, 0.5D0, 0.25D0/
      END
! EMIT-CONTAINS: module common_state
! EMIT-CONTAINS: real(kind=real64) :: w(4)
! EMIT-CONTAINS: use common_state, only: x, w, n
! EMIT-CONTAINS: use common_state, only: y => x, v => w, m => n
! EMIT-CONTAINS: use common_tally, only: nc => ncall
! EMIT-CONTAINS: integer :: kv(3) = 5
! EMIT-CONTAINS: character(len=6) :: tag = 'start'
! EMIT-CONTAINS: use common_labels, only: label => tag, list => names
! EMIT-CONTAINS: ! sfort: BLOCK DATA SETUP: its values initialize common_init, common_labels
! EMIT-CONTAINS: common /mixed/ r
! EMIT-CONTAINS: common /eqv/ a, b
! EMIT-CONTAINS: common /pair/ p1, p2
! EMIT-CONTAINS: common /split/ s1, s2
! EMIT-CONTAINS: BLOCK DATA VALUES
! EMIT-LACKS: module common_mixed
! EMIT-LACKS: module common_eqv
! EMIT-LACKS: module common_pair
! EMIT-LACKS: common /state/
