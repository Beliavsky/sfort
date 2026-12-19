! SFORT-OPTIONS: -ffixed-form
C     The backend moves a block that only one GO TO leads to, and that ends
C     with RETURN or STOP, to that GO TO (IF (c) GO TO l becomes an IF
C     construct of it), with its comments; not into a DO loop whose
C     variable it may define. A block of at most three simple statements
C     ending so is copied to each GO TO leading to it. A GO TO a DO loop's terminal CONTINUE is
C     CYCLE, and a GO TO the statement after the loop EXIT, the loop named
C     (loop and its label) when another loop is between.
      PROGRAM BACKEND_GOTO_BLOCKS
      INTEGER I, N, M
      REAL S
      EXTERNAL SAFE, FIRST, SUMPOS, FIND2, HYP, LNB, ROWS, CHECK, CLAMP
      REAL SAFE, HYP, LNB, X
      INTEGER FIRST, FIND2, CHECK
      PRINT *, SAFE(6.0, 2.0), SAFE(1.0, 0.0), SAFE(-1.0, 2.0)
      PRINT *, FIRST(3), FIRST(7)
      PRINT *, HYP(3.0, 4.0), HYP(1.0, 0.0)
      PRINT *, LNB(2), LNB(8), LNB(16), LNB(10)
      CALL ROWS
      PRINT *, CHECK(0, 1.0), CHECK(2, -1.0), CHECK(2, 1.0)
      X = 3.0
      CALL CLAMP(X)
      PRINT *, X
      X = -3.0
      CALL CLAMP(X)
      PRINT *, X
      X = 0.5
      CALL CLAMP(X)
      PRINT *, X
      CALL SUMPOS(S, N)
      PRINT *, S, N
      DO 10 I = 1, 3
         M = I
         PRINT *, I, FIND2(M)
   10 CONTINUE
      END

C     Blocks reached only by IF (c) GO TO, after a RETURN.
      REAL FUNCTION SAFE(X, Y)
      REAL X, Y
      IF (Y .EQ. 0.0) GO TO 20
      IF (X .LT. 0.0) GO TO 30
      SAFE = X / Y
      RETURN
C     Dividing by zero.
   20 SAFE = -1.0
      RETURN
C     A negative numerator.
   30 SAFE = -2.0
      RETURN
      END

C     A block moved into a DO loop, which does not define its variable;
C     the GO TO the terminal CONTINUE past statements is IF ... THEN.
      INTEGER FUNCTION FIRST(N)
      INTEGER N, K, M
      M = 0
      DO 40 K = 1, 10
         IF (MOD(K, 2) .EQ. 0) GO TO 40
         IF (K * N .GT. 20) GO TO 50
         M = M + K
   40 CONTINUE
      FIRST = M
      RETURN
   50 FIRST = -M
      RETURN
      END

C     GO TO the statement after the loop is EXIT (GO TO 70, of the inner
C     loop); GO TO 80, the block that ends the subroutine, gets a copy of it.
      SUBROUTINE SUMPOS(S, N)
      REAL S
      INTEGER N, I, J
      REAL A(4, 3)
      DATA A /1, 2, -3, 4, 5, -6, 7, 8, 9, 10, 11, -12/
      S = 0.0
      N = 0
      DO 70 J = 1, 3
         DO 60 I = 1, 4
            IF (A(I, J) .LT. 0.0) GO TO 70
            S = S + A(I, J)
            N = N + 1
            IF (N .GE. 8) GO TO 80
   60    CONTINUE
   70 CONTINUE
   80 PRINT *, 'SUMPOS', S, N
      END

C     A block that defines the variable of the loop it would go into stays.
      INTEGER FUNCTION FIND2(M)
      INTEGER M, I
      DO 90 I = 1, 5
         IF (I .EQ. M + 1) GO TO 100
   90 CONTINUE
      FIND2 = 0
      RETURN
  100 DO 110 I = 1, 2
         M = M + I
  110 CONTINUE
      FIND2 = M
      RETURN
      END
C     A block running to the end of the function, moved with a RETURN.
      REAL FUNCTION HYP(X, Y)
      REAL X, Y, A
      IF (ABS(X) .LE. ABS(Y)) GO TO 10
      A = Y / X
      HYP = ABS(X) * SQRT(1.0 + A*A)
      RETURN
   10 IF (Y .EQ. 0.0) GO TO 20
      A = X / Y
      HYP = ABS(Y) * SQRT(1.0 + A*A)
      RETURN
   20 HYP = 0.0
      END

C     GO TO 50, the statement after the IF construct each block is the
C     end of, left out: nested IF and ELSE.
      REAL FUNCTION LNB(B)
      INTEGER B
      IF (B .NE. 2) GO TO 10
      LNB = .69314718055995
      GO TO 50
   10 IF (B .NE. 8) GO TO 20
      LNB = 2.0794415416798
      GO TO 50
   20 IF (B .NE. 16) GO TO 30
      LNB = 2.7725887222398
      GO TO 50
   30 LNB = LOG(FLOAT(B))
   50 LNB = LNB * 2.0
      END
C     GO TO the outer loop's terminal CONTINUE from an inner loop, with
C     statements after the inner loop: a named CYCLE.
      SUBROUTINE ROWS
      INTEGER I, J, M(3, 3)
      DATA M /1, 2, 3, 4, -5, 6, 7, 8, 9/
      DO 20 I = 1, 3
         DO 10 J = 1, 3
            IF (M(I, J) .LT. 0) GO TO 20
   10    CONTINUE
         PRINT *, 'ROW', I, 'HAS NO NEGATIVE'
   20 CONTINUE
      END
C     An exit block two GO TOs lead to: copied to both.
      INTEGER FUNCTION CHECK(N, X)
      INTEGER N
      REAL X
      IF (N .LT. 1) GO TO 90
      IF (X .LT. 0.0) GO TO 90
      CHECK = 0
      RETURN
C     Bad arguments.
   90 CHECK = -1
      RETURN
      END

C     A block the statement before falls into: copied, and kept.
      SUBROUTINE CLAMP(X)
      REAL X
      IF (X .GT. 1.0) GO TO 15
      IF (X .GE. 0.0) RETURN
      X = 0.0
   15 X = MIN(X, 1.0)
      RETURN
      END
! EMIT-LACKS: go to 90
! EMIT-LACKS: go to 15
! EMIT-CONTAINS: if (n < 1) then
! EMIT-CONTAINS: if (x > 1.0) then
! EMIT-CONTAINS: if (m(i, j) < 0) cycle loop20
! EMIT-CONTAINS: hyp_res = 0.0
! EMIT-LACKS: go to 50
! EMIT-CONTAINS: if (y == 0.0) then
! EMIT-CONTAINS: !     Dividing by zero.
! EMIT-CONTAINS: if (mod(k, 2) /= 0) then
! EMIT-CONTAINS: if (a(i, j) < 0.0) exit
! EMIT-CONTAINS: if (n >= 8) then
! EMIT-CONTAINS: go to 100
! EMIT-LACKS: go to 20
! EMIT-LACKS: go to 30
! EMIT-LACKS: go to 50
! EMIT-LACKS: go to 40
! EMIT-LACKS: go to 70
! EMIT-LACKS: go to 80
