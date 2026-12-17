! SFORT-OPTIONS: -ffixed-form
C     A literal that ends before column 72, continued by a line starting
C     with a quote: the blanks up to column 72 come between, so the quotes
C     are two literals, not a doubled quote.
      PROGRAM SPLIT_QUOTE_SHORT
      CHARACTER*40 MSG
      DATA MSG /'G(t,y,y'
     *')=0'/
      PRINT *, MSG
      END
! EXPECT-EXIT: 1
! EXPECT-STDERR: fixed_form_split_quote_short.f90:8:7: error: expected "/", found a character literal
