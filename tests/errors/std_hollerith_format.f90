! SFORT-OPTIONS: -ffixed-form -std=f95
C     The H edit descriptor was deleted in Fortran 95.
      PROGRAM P
      PRINT 10
   10 FORMAT (5HHELLO)
      END
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_hollerith_format.f90:5:15: error: the H edit descriptor was deleted in Fortran 95, not allowed with -std=f95
