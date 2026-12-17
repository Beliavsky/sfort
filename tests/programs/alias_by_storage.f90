! SFORT-OPTIONS: -ffixed-form
C     One array passed twice, as whole array and element or as two
C     elements, to array dummies with INTENT (NSWC's HFTI calls Lawson and
C     Hanson's H12 with A(I,1) and A; RFFTB1 gets WSAVE and WSAVE(N+1);
C     SCOPY(N, X, 0, X, 1) fills X with X(1)): the dummies share the
C     actual's storage, as in compiled code. A scalar for an INTENT(IN)
C     dummy and for a dummy without INTENT that the procedure only passes
C     on, here to a dummy procedure (MINPACK's HYBRD(FCN, N, ..., N, ...)),
C     or uses in subscripts (LINPACK's CGEFA(A, N, N, ...)).
      PROGRAM ALBS
      REAL A(3,4), W(10), X(5)
      INTEGER I, J, N
      EXTERNAL SHOWN
      DO J = 1, 4
         DO I = 1, 3
            A(I,J) = 10*I + J
         END DO
      END DO
C     COLUMN 1 SCALED, THEN ADDED TO THE OTHER COLUMNS
      CALL HOUSE(A(1,1), A, 3, 4)
      PRINT '(4F8.1)', ((A(I,J), J = 1, 4), I = 1, 3)
      DO I = 1, 10
         W(I) = I
      END DO
      CALL PARTS(5, W, W(6))
      PRINT '(10F6.1)', W
      X = (/ 7.0, 1.0, 2.0, 3.0, 4.0 /)
      CALL COPY(5, X, 0, X, 1)
      PRINT '(5F6.1)', X
      N = 3
      CALL HYB(SHOWN, N, A, N)
      CALL GEFA(A, N, N)
      PRINT '(4F8.1)', ((A(I,J), J = 1, 4), I = 1, 3)
      END
C
      SUBROUTINE HOUSE(U, C, LDC, NC)
      INTEGER, INTENT(IN) :: LDC, NC
      REAL, INTENT(INOUT) :: U(*), C(LDC,*)
      INTEGER I, J
      DO I = 1, LDC
         U(I) = U(I) / 2
      END DO
      DO J = 2, NC
         DO I = 1, LDC
            C(I,J) = C(I,J) + U(I)
         END DO
      END DO
      END
C
      SUBROUTINE PARTS(N, R, CH)
      INTEGER, INTENT(IN) :: N
      REAL, INTENT(INOUT) :: R(N), CH(N)
      INTEGER I
      DO I = 1, N
         CH(I) = R(I) * 2
      END DO
      END
C
      SUBROUTINE COPY(N, SX, INCX, SY, INCY)
      INTEGER, INTENT(IN) :: N, INCX, INCY
      REAL, INTENT(IN) :: SX(*)
      REAL, INTENT(INOUT) :: SY(*)
      INTEGER I
      DO I = 1, N
         SY(1 + (I-1)*INCY) = SX(1 + (I-1)*INCX)
      END DO
      END
C
      SUBROUTINE HYB(FCN, N, FJAC, LDFJAC)
      INTEGER :: N
      INTEGER, INTENT(IN) :: LDFJAC
      REAL, INTENT(INOUT) :: FJAC(LDFJAC,N)
      EXTERNAL FCN
      CALL FCN(N, FJAC(1,1))
      END
C
      SUBROUTINE SHOWN(N, V)
      INTEGER N
      REAL V
      PRINT *, 'N =', N, ' V =', V
      END
C
      SUBROUTINE GEFA(A, LDA, N)
      INTEGER, INTENT(IN) :: LDA
      INTEGER :: N
      REAL, INTENT(INOUT) :: A(LDA,*)
      REAL ABS1, Z
      INTEGER K
      ABS1(Z) = ABS(Z)
      DO K = 1, N
         IF (ABS1(A(N,K)) .GT. 30.0) A(N,K) = -A(N,K)
      END DO
      END
