C     A COMMENT IN COLUMN 1
      PROGRAM P
      INTEGER I, ISUM
      ISUM = 0
      DO 10 I = 1,
     &          3
         ISUM = ISUM + I
   10 CONTINUE
      PRINT *, ISUM
      END
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_fixed_real.f90:6:6: error: "&" is only valid at the end or start of a line
