C SFIX-OPTIONS: --enddo
C     DO loops ended by a labeled statement, written with END DO: a CONTINUE
C     becomes END DO under its DO; loops sharing a label each get one; one
C     ending on another statement gets an END DO after it; a label a GO TO
C     in the loop uses stays, on the END DO. Sequence numbers past column
C     72 keep their columns.
      PROGRAM ENDDO
      REAL A(4), T(3,3), S
      DATA A /1., -4., 9., 16./
      CALL SUMS(A, 4, S, T)
      PRINT *, A, S, T(2,2)
      END
      SUBROUTINE SUMS(A, N, S, T)
      INTEGER N, I, J
      REAL A(N), S, T(3,3)
      S = 0
      DO 10 I = 1, N
         S = S + A(I)
   10 CONTINUE
      DO 20, I = 1, 3
         DO 20 J = 1, 3
            T(I,J) = I + J
   20 CONTINUE
      DO 30 I = 1, N
         IF (A(I) .LT. 0) GO TO 30
         A(I) = SQRT(A(I))
   30 CONTINUE
      DO 40 I = 1, N
   40 A(I) = A(I) + 1
      do 50 i = 1, n                                                    SEQ00010
         a(i) = 2*a(i)                                                  SEQ00020
   50 continue                                                          SEQ00030
      END
