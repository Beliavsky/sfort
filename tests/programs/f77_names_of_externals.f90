! SFORT-OPTIONS: -ffixed-form
C     Implicitly typed names in FORTRAN 77 units, as NSWC has them: a name
C     a unit assigns to, or passes as an actual argument, without declaring
C     it EXTERNAL, is a variable of the unit even where an external
C     procedure of the file has that name (KM, RK, F1 below), also when it
C     is read before the assignment; an undeclared scalar in EQUIVALENCE has
C     its implicit type; and a function may change an implicitly typed
C     dummy (it is not INTENT(IN)). (A procedure passed for a dummy its
C     subroutine never uses: the multi-file test f77_unused_procedure_arg.)
      PROGRAM F77NX
      REAL Y, E
      EQUIVALENCE (I, II)
      CALL S(X)
      PRINT *, X
      KM = 4
      PRINT *, KM
      I = 5
      PRINT *, II
      Y = F(2.0, E)
      PRINT *, Y, E
      CALL PASS(Z)
      PRINT *, Z
      END

      SUBROUTINE S(X)
      GO TO 20
   10 X = RK + KM
      RETURN
   20 RK = 2.5
      KM = 3
      GO TO 10
      END

      COMPLEX FUNCTION KM(K2)
      KM = CMPLX(K2, 0)
      END

      SUBROUTINE RK(N)
      N = 1
      END

      FUNCTION F(X, ERR)
      ERR = X/10
      F = X*X
      END

      FUNCTION F1(X)
      F1 = X
      END

      SUBROUTINE PASS(Z)
      CALL SETF(F1)
      Z = F1
      END

      SUBROUTINE SETF(V)
      V = 1.5
      END
