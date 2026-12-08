      PROGRAM E
      IMPLICIT NONE
      X = 1
      END
! SFORT-OPTIONS: -ffixed-form
! EXPECT-EXIT: 1
! EXPECT-STDERR: fixed_form_implicit_none.f90:3:7: error: undeclared variable "x"
