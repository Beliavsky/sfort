! SFORT-OPTIONS: -ffixed-form
C     What the backend leaves out or writes more simply: a RETURN just
C     before END; a comment line of only "C" (a blank line between two
C     comment paragraphs, else nothing); .NOT. of a relation that has an
C     exact opposite (the loop's EXIT, and by De Morgan's laws), one
C     IMPLICIT NONE in the module of procedures, which is PRIVATE with
C     PUBLIC for what the program uses.
C
      PROGRAM TIDY
      INTEGER N, K
      DOUBLE PRECISION X, F
      N = 3
      K = 0
      X = 64.0D0
C     HALVE X UNTIL IT IS ONE.
C
C     (A PARAGRAPH BREAK ABOVE.)
   10 CONTINUE
      X = X/2
      K = K + 1
      IF (X .NE. 1.0D0) GO TO 10
      PRINT *, X, K, F(X, N)
      CALL CHECK(N)
      END
C
      DOUBLE PRECISION FUNCTION F(X, N)
      DOUBLE PRECISION X
      INTEGER N
      F = X*N
      IF (N .GT. 2 .AND. N .LT. 10) F = F + 1
      RETURN
      END
C
      SUBROUTINE CHECK(N)
      INTEGER N
      IF (.NOT. (N .EQ. 1 .OR. N .EQ. 2)) PRINT *, 'N IS NOT 1 OR 2'
      RETURN
      END
! EMIT-CONTAINS: if (x == 1.0_dp) exit
! EMIT-CONTAINS: if (n /= 1 .and. n /= 2) print *, 'N IS NOT 1 OR 2'
! EMIT-CONTAINS: public :: f, check
! EMIT-LACKS: return
! EMIT-LACKS: .not.
! EMIT-CONTAINS: !     HALVE X UNTIL IT IS ONE.
