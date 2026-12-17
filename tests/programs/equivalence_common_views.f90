! SFORT-OPTIONS: -ffixed-form
C     A COMMON block that an EQUIVALENCE lays an array over (RMOVE in
C     OTHER) is defined through any of its names (WORRY(PART) here, then
C     RMOVE there); a statement function's argument may have a subscript
C     that EQUIVALENCE shares storage with (MATH77's DINTNS).
      PROGRAM EQ5
      DOUBLE PRECISION LOCAL(2), WORRY(2), ALOCAL, TA, TB, TDECR, ZL1
      INTEGER PART
      COMMON /DINTC/ LOCAL, WORRY, TA, TB
      EQUIVALENCE (LOCAL(1), ALOCAL)
      TDECR(ZL1)=TA+(ZL1-TA)*((ZL1-TA)/TB)
      TA = 1
      TB = 2
      PART = 2
      WORRY(PART) = 5
      ALOCAL = 3
      LOCAL(2) = -1
      WORRY(1) = -2
      ALOCAL = TDECR(ALOCAL)
      WORRY(PART) = TDECR(WORRY(PART))
      PRINT *, ALOCAL, WORRY(PART), LOCAL(1)
      CALL OTHER
      CALL EQ6
      END
      SUBROUTINE OTHER
      DOUBLE PRECISION LOCAL(2), WORRY(2), TA, TB, RMOVE(6)
      COMMON /DINTC/ LOCAL, WORRY, TA, TB
      EQUIVALENCE (LOCAL(1), RMOVE)
      PRINT *, RMOVE
      END
      SUBROUTINE EQ6
      DOUBLE PRECISION WORRY(2), TA, TDECR, ZL1, Y
      INTEGER PART, IV(2)
      COMMON /DINTD/ WORRY, TA
      COMMON /DINTE/ PART
      EQUIVALENCE (IV(1), PART)
      TDECR(ZL1)=TA+ZL1*2
      TA = 1
      PART = 2
      WORRY(PART) = 5
      WORRY(PART) = TDECR(WORRY(PART))
      Y = TDECR(WORRY(PART))
      PRINT *, WORRY(PART), Y, IV(1)
      END
