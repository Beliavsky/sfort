! SFORT-OPTIONS: -ffixed-form
C     DATA for one of several names declared in one statement saves that
C     name only: the Fortran backend once wrote SAVE for all of them, an
C     external function too, which gfortran rejects (NSWC's RKFS).
      PROGRAM SV
      REAL Y
      CALL S(Y)
      PRINT *, Y
      END
      SUBROUTINE S(Y)
      REAL, INTENT(OUT) :: Y
      REAL :: REMIN, EPS, SPMPAR
      DATA REMIN/1.E-12/
      EPS = SPMPAR(1)
      Y = REMIN + EPS
      END
      REAL FUNCTION SPMPAR(I)
      INTEGER I
      SPMPAR = EPSILON(1.0) * I
      END
C EMIT-CONTAINS: real, parameter :: remin = 1.e-12
C EMIT-LACKS: save
