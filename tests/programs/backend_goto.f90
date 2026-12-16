! SFORT-OPTIONS: -ffixed-form
C     The backend writes GO TOs that form loops and branches as constructs:
C     a backward GO TO as DO (DO WHILE when the loop starts by leaving it),
C     the GO TOs inside it back to its start CYCLE and out of it EXIT; an
C     arithmetic IF or computed GO TO and the blocks it branches to as IF or
C     SELECT CASE (out of range as CASE DEFAULT, a NaN to the third label);
C     IF (c) GO TO past statements as IF (.NOT. c) THEN. A GO TO out of a
C     loop within, and a label READ branches to, stay.
      PROGRAM BACKEND_GOTO
      INTEGER I, J, K, N, M
      REAL X, Y, ZERO
      EXTERNAL F
      REAL F
C     A loop closed by an unconditional GO TO, left by GO TO the next.
      I = 0
   10 I = I + 1
      IF (I .GT. 5) GO TO 20
      IF (MOD(I, 2) .EQ. 0) GO TO 10
      PRINT *, 'ODD', I
      GO TO 10
   20 PRINT *, 'DONE 1', I
C     A DO WHILE: the test first.
      N = 1
   30 IF (N .GE. 100) GO TO 40
      N = N * 3
      GO TO 30
   40 PRINT *, 'N', N
C     A repeat-until loop.
      M = 0
   50 CONTINUE
      M = M + 7
      IF (M .LT. 30) GO TO 50
      PRINT *, 'M', M
C     A skip, and a skip with an else.
      DO 60 K = 1, 4
         IF (K .EQ. 2) GO TO 55
         PRINT *, 'NOT TWO', K
   55    IF (K .GT. 2) GO TO 57
         PRINT *, 'SMALL', K
         GO TO 60
   57    PRINT *, 'LARGE', K
   60 CONTINUE
C     A computed GO TO, index out of range included.
      DO 90 K = 0, 4
         GO TO (70, 80, 70), K
         PRINT *, 'OUT OF RANGE', K
         GO TO 90
   70    PRINT *, 'ONE OR THREE', K
         GO TO 90
   80    PRINT *, 'TWO', K
   90 CONTINUE
C     Arithmetic IFs: INTEGER with two labels the same; REAL of a function.
      DO 120 K = -1, 1
         IF (K) 100, 110, 100
  100    PRINT *, 'NONZERO', K
         GO TO 120
  110    PRINT *, 'ZERO', K
  120 CONTINUE
      X = 2.0
      IF (F(X) - 4.0) 130, 140, 150
  130 PRINT *, 'LT'
      GO TO 160
  140 PRINT *, 'EQ'
      GO TO 160
  150 PRINT *, 'GT'
  160 CONTINUE
C     A NaN goes to the third label.
      ZERO = 0.0
      Y = ZERO / ZERO
      IF (Y) 170, 170, 180
  170 PRINT *, 'NOT NAN'
      GO TO 190
  180 PRINT *, 'NAN OR POSITIVE'
  190 CONTINUE
C     A GO TO out of an inner DO loop stays a GO TO.
      J = 0
  200 J = J + 1
      DO 210 K = 1, 3
         IF (J * K .GT. 4) GO TO 220
  210 CONTINUE
      GO TO 200
  220 PRINT *, 'J K', J, K
C     A label also an END= target stays.
      OPEN (10, STATUS='SCRATCH')
      WRITE (10, *) 1
      WRITE (10, *) 2
      REWIND 10
  230 READ (10, *, END=240) N
      PRINT *, 'READ', N
      GO TO 230
  240 PRINT *, 'END OF FILE'
      CLOSE (10)
      END
      REAL FUNCTION F(X)
      REAL X
      PRINT *, 'F CALLED'
      F = X * X
      END
! EMIT-CONTAINS: if (mod(i, 2) == 0) cycle
! EMIT-CONTAINS: do while (n < 100)
! EMIT-CONTAINS: if (m >= 30) exit
! EMIT-CONTAINS: if (k <= 2) then
! EMIT-CONTAINS: case (1, 3)
! EMIT-CONTAINS: if (k /= 0) then
! EMIT-CONTAINS: sfort_aif = f(x) - 4.0
! EMIT-CONTAINS: if (y <= 0) then
! EMIT-CONTAINS: if (j*k > 4) go to 220
! EMIT-CONTAINS: read (10, *, end=240) n
! EMIT-LACKS: go to 10
! EMIT-LACKS: go to 90
! EMIT-LACKS: go to 160
