! SFORT-OPTIONS: -ffixed-form
C     A name declared with a type that the unit never references as a
C     function is a variable there, also where the program has an external
C     function of that name of another type (NSWC's FXSHFR has SI in COMMON,
C     and a function SI).
      PROGRAM VNF
      DOUBLE PRECISION SR, SI
      COMMON /GLOBAL/ SR, SI
      REAL SI2
      SR = 1.5D0
      SI = 2.5D0
      CALL SHOW
      PRINT *, SI2(2.0)
      END
      SUBROUTINE SHOW
      DOUBLE PRECISION SR, SI
      COMMON /GLOBAL/ SR, SI
      PRINT *, SR + SI
      END
      REAL FUNCTION SI(X)
      REAL X
      SI = X
      END
      REAL FUNCTION SI2(X)
      REAL X, SI
      SI2 = SI(X) * 2
      END
