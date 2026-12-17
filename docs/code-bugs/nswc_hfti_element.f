C     NSWC's HFTI (from Lawson and Hanson) passes A(1,J+1) to H12 for
C     every J up to N, so A(1,N+1), past the end of A(MDA,N), when J = N.
C     H12 then processes N-J = 0 columns and uses none of it, but the
C     actual argument must be an element of A (F2018 9.5.3.2).
      PROGRAM HFTIEL
      REAL A(3,2)
      INTEGER J
      A = 1.0
      DO J = 1, 2
         CALL H12(A(1,J), A(1,J+1), 2-J)
      END DO
      PRINT *, A(1,2)
      END
      SUBROUTINE H12(U, C, NCV)
      INTEGER NCV
      REAL U(*), C(3,*)
      INTEGER J
      DO J = 1, NCV
         C(1,J) = C(1,J) + U(1)
      END DO
      END
