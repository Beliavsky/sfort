! SFORT-OPTIONS: -ffixed-form
C     The backend writes blank COMMON as module blank_common, and a block
C     a unit continues in another COMMON statement as one USE of all its
C     objects; a unit naming only the first objects (FEW) uses those.
      PROGRAM P
      INTEGER N, M
      REAL A(3), B
      COMMON N, A
      COMMON /S/ M
      COMMON B
      COMMON /S/ X, Y
      N = 2
      A = 1.5
      B = 4.0
      M = 7
      X = 0.5
      Y = 0.25
      CALL SHOW
      CALL FEW
      END
      SUBROUTINE SHOW
      INTEGER K, L
      REAL Z(3), W
      COMMON K, Z, W
      COMMON /S/ L, U, V
      PRINT *, K, Z, W, L, U + V
      END
      SUBROUTINE FEW
      COMMON KK
      PRINT *, 'FEW', KK
      END
! EMIT-CONTAINS: module blank_common
! EMIT-CONTAINS: use blank_common, only: n, a, b
! EMIT-CONTAINS: use common_s, only: m, x, y
! EMIT-CONTAINS: use common_s, only: l => m, u => x, v => y
! EMIT-CONTAINS: use blank_common, only: kk => n
! EMIT-LACKS: common /s/
! EMIT-LACKS: common //
