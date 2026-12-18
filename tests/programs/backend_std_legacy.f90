! SFORT-OPTIONS: -ffixed-form -std=legacy
C     With -std=legacy, --compile gives gfortran -std=legacy too. The
C     translation puts every unit in one file, where gfortran checks calls
C     across units: here A passes on the function it is given (F) to B,
C     whose dummy V is a variable it never uses, as NSWC's IEGS passes
C     RHFCN to ITERT. Without -std=legacy gfortran rejects that.
      PROGRAM BSTDL
      EXTERNAL G
      CALL A(G, X)
      PRINT *, X
      END

      FUNCTION G(X)
      G = X
      END

      SUBROUTINE A(F, X)
      EXTERNAL F
      X = 2.5
      CALL B(F, X)
      END

      SUBROUTINE B(V, X)
      X = X + 1
      END
