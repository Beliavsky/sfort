! SFORT-OPTIONS: -ffixed-form --keep-external
C     --keep-external: the external procedures stay external, as written,
C     and the units calling them declare them as before.
      PROGRAM KEEPX
      REAL H
      EXTERNAL G
      CALL A(G, X)
      PRINT *, X, H(X)
      END
      FUNCTION G(X)
      G = 2*X
      END
      SUBROUTINE A(F, X)
      EXTERNAL F
      X = F(2.5)
      END
      FUNCTION H(Y)
      H = Y + 1
      END
! EMIT-LACKS: _procs
! EMIT-CONTAINS: real :: h
