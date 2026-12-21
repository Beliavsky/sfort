! SFORT-OPTIONS: -ffixed-form -std=legacy --named-constants
C     --named-constants under implicit typing: a name the first assignments
C     give a constant (a literal, as nothing is declared before it) becomes
C     a named constant declared with its implicit type; not a function's
C     result, nor a name changed later.
      PROGRAM IMPL
      N = 8
      X = 1.5
      K = 0
      DO 10 I = 1, N
        K = K + I
   10 CONTINUE
      PRINT *, N, X, K, F(X)
      END
      FUNCTION F(Y)
      C = 3.0
      F = C*Y
      END
! EMIT-CONTAINS: integer, parameter :: n = 8
! EMIT-CONTAINS: real, parameter :: x = 1.5
! EMIT-CONTAINS: real, parameter :: c = 3.0
! EMIT-CONTAINS: k = 0
