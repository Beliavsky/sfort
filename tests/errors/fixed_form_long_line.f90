      PROGRAM L
      PRINT *, 'A LINE LONGER THAN SEVENTY-TWO COLUMNS IS CUT AT 72 HERE', 1
      END
! SFORT-OPTIONS: -ffixed-form
! EXPECT-EXIT: 1
! EXPECT-STDERR: fixed_form_long_line.f90:2:16: error: unterminated character literal
