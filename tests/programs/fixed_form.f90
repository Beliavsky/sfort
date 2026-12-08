! SFORT-OPTIONS: -ffixed-form
C     Fixed source form (FORTRAN 77): comments with C, c, * and !, labels in
C     columns 1-5, continuation lines (one splitting a number, one inside a
C     character string, which keeps its blanks to column 72), a tab-format
C     line and its continuation, text past column 72 ignored, INCLUDE (in
C     fixed form too), implicit typing by default, shared DO termination,
C     arithmetic IF, FORMAT continued.
c     lower-case comment
*     star comment
      PROGRAM FIXEDFORM
      IMPLICIT DOUBLE PRECISION (A-H, O-Z)
      INTEGER I, J, N, ISUM
      PARAMETER (N = 5)
      DIMENSION X(N)
      CHARACTER*40 MSG
      INCLUDE 'fixed_form_consts.inc'
      ISUM = 0
      DO 20 I = 1, N
         DO 20 J = 1,
     &             I
            ISUM = ISUM + J
   20 CONTINUE
      X(1) = 12
     +34.5D0
      DO 30 I = 2, N
         X(I) = X(I-1) / 2 + PI
   30 CONTINUE
      MSG = 'A STRING THAT IS CONTINUED ACROSS
     1 TWO LINES'
      PRINT *, ISUM, X(1), X(N)
      PRINT *, MSG
      PRINT *, 'THIS TEXT ENDS AT COLUMN 72 EXACTLY, MORE IS IGNORED'    IGNORED
	CALL SHOW(ISUM
	1   )
      IF (ISUM - 35) 40, 50, 60
   40 PRINT *, 'LESS'
      GO TO 70
   50 PRINT *, 'EQUAL'
      GO TO 70
   60 PRINT *, 'MORE'
   70 CONTINUE
      END
      SUBROUTINE SHOW(K)
      INTEGER K
      WRITE (*, 100) K, K * 2
  100 FORMAT (1X, 'K =', I5,
     &        ' TWICE =', I6)
      RETURN
      END
