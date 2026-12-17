! SFORT-OPTIONS: -ffixed-form
C     A dummy that is only called, without EXTERNAL or a type, under
C     IMPLICIT NONE: a dummy subroutine (NSWC's DCPSC and CHKPRM), which
C     the Fortran backend translates.
      PROGRAM DS
      EXTERNAL SHOW
      CALL RUN(SHOW, 3)
      END
      SUBROUTINE RUN(FUN, N)
      IMPLICIT NONE
      INTEGER N, I
      DO I = 1, N
         CALL FUN(I)
      END DO
      END
      SUBROUTINE SHOW(I)
      INTEGER I
      PRINT *, 'I =', I
      END
C EMIT-CONTAINS: call fun(i)
