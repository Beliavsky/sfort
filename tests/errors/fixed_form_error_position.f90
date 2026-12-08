      PROGRAM E
      INTEGER I
      I = 1
      J = I +
     &    K
      PRINT *, J
      END
! SFORT-OPTIONS: -ffixed-form
! EXPECT-EXIT: 2
! EXPECT-STDERR: fixed_form_error_position.f90:4:13: error: variable "k" is used before it is defined
