! SFORT-OPTIONS: -ffixed-form
C     Fixed form ignores blanks, and old code groups the digits of long
C     constants (MATH77: .70710 67811 86547 ...D0, ... 007 D+2: an
C     exponent after a number with a point, unlike DO 10 D1); and a quote in column
C     72 with another at the start of the continuation line is a doubled
C     quote, one ' in the string.
      PROGRAM FIXED_FORM_DIGIT_GROUPS
      DOUBLE PRECISION SPI4, PIHALF
      INTEGER I, J, K1
      PARAMETER (SPI4 = .70710 67811 86547 52440 08443 62104 8490D0)
      PARAMETER (PIHALF = 1.5707 96326 79489 66192 31322D0)
      DOUBLE PRECISION P0
      PARAMETER (P0 = +0.75040 94990 77712 22174 55611 007 D+2 )
      INTEGER D1
      CHARACTER*100 MSG
      DATA MSG /'BDF:
     *Last and next step BDF order =$I. Could not solve G(t,y,yxxxxxxxx'
     *')=0 for y''.'/
      I = 1 000 000
      K1 = 2
      J = I + 2 00
      PRINT *, SPI4, PIHALF, I, J, K1
      PRINT *, P0
      DO 10 D1 = 1, 2
         PRINT *, D1
   10 CONTINUE
      PRINT *, TRIM(MSG)
      PRINT *, 'Digits in a string stay apart: 1 2 3'
      END
