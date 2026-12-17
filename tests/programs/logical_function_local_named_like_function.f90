! SFORT-OPTIONS: -ffixed-form
C     A LOGICAL FUNCTION with a variable named like an external function
C     another unit calls: the base type of a FUNCTION node (a number) was
C     once followed as a node, which led to the other unit's call, and the
C     variable was taken as that function (NSWC's SWPTST and COS1).
      PROGRAM P
      END
      SUBROUTINE RUN
      LOGICAL SW
      REAL COS1
      PRINT *, COS1(2.0), SW(2.0)
      END
      LOGICAL FUNCTION SW(X)
      IMPLICIT NONE
      REAL, INTENT(IN) :: X
      REAL :: COS1
      COS1 = X*2
      SW = COS1 .GT. 1
      END
      REAL FUNCTION COS1(X)
      REAL X
      COS1 = X
      END
