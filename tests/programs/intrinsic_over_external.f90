! SFORT-OPTIONS: -ffixed-form
C     A program with an external function ERF: a unit that references ERF
C     without declaring it calls the intrinsic, as the standard has it
C     (NSWC's AERF and its own ERF); only EXTERNAL makes it the program's.
      PROGRAM IE
      IMPLICIT NONE
      REAL A, B
      EXTERNAL B
      PRINT '(F8.5)', A(0.5)
      PRINT '(F8.5)', B(0.5)
      END
      REAL FUNCTION A(X)
      IMPLICIT NONE
      REAL, INTENT(IN) :: X
      A = ERF(X)
      END
      REAL FUNCTION B(X)
      IMPLICIT NONE
      REAL, INTENT(IN) :: X
      REAL ERF
      EXTERNAL ERF
      B = ERF(X)
      END
      REAL FUNCTION ERF(X)
      IMPLICIT NONE
      REAL, INTENT(IN) :: X
      ERF = 2*X
      END
