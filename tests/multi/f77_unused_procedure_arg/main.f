C     A procedure passed for a dummy argument that its subroutine never
C     uses, which FORTRAN 77 allows (NSWC's IEGS passes its function RHFCN
C     on to ITERT, which has no use for it): sfort passes a zero instead.
C     (In two files: gfortran rejects it when it sees both units.)
      PROGRAM F77UP
      EXTERNAL G
      CALL APPLY(G, 2.0, Y)
      PRINT *, Y
      END

      FUNCTION G(X)
      G = X + 1
      END

      SUBROUTINE APPLY(H, X, Y)
      EXTERNAL H
      Y = H(X)
      CALL UNUSED(H, Y)
      END
