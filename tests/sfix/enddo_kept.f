C SFIX-OPTIONS: --enddo --verbose
C     Loops left as written: one whose label a GO TO from outside it
C     names (DO 10), and loops sharing a label a GO TO names (DO 20), where
C     an END DO would not do what the GO TO did. DO 30 is rewritten.
      PROGRAM KEPT
      INTEGER I, J, K
      K = 0
      I = 0
      I = I + 1
      IF (I .GT. 3) GO TO 10
      DO 10 J = 1, 2
         K = K + J
   10 CONTINUE
      DO 20 I = 1, 2
         DO 20 J = 1, 2
            IF (J .EQ. 2) GO TO 20
            K = K + 1
   20 CONTINUE
      DO 30 I = 1, 2
         K = K + I
   30 CONTINUE
      PRINT *, K
      END
