! SFORT-OPTIONS: -ffixed-form -std=f95
C     ASSIGN and the assigned GO TO were deleted in Fortran 95.
      PROGRAM P
      ASSIGN 10 TO K
      GO TO K, (10)
   10 PRINT *, 'ok'
      END
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_assign.f90:4:7: error: the ASSIGN statement was deleted in Fortran 95, not allowed with -std=f95
