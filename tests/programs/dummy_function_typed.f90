! SFORT-OPTIONS: -ffixed-form
C     A dummy given only a type and referenced as a function is a dummy
C     function (NSWC's QXRRD, BSRH): in a function, where dummies the body
C     does not change are otherwise taken as INTENT(IN), and in a subroutine.
      PROGRAM DFT
      REAL SQ, G, Y
      EXTERNAL SQ
      PRINT *, G(SQ, 3.0)
      CALL H(SQ, 2.0, Y)
      PRINT *, Y
      END
      REAL FUNCTION G(F, X)
      REAL F, X
      G = F(X) + 1
      END
      SUBROUTINE H(F, X, Y)
      REAL F, X, Y
      Y = F(X + 1) - F(X)
      END
      REAL FUNCTION SQ(X)
      REAL X
      SQ = X*X
      END
