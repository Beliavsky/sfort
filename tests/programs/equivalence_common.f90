! SFORT-OPTIONS: -ffixed-form
C     EQUIVALENCE with objects of COMMON blocks, whose storage the others
C     share (MATH77's DIVA: EQUIVALENCE (KEXIT, IOP17); DINTM: (AACUM,
C     RMOVE)), and CHARACTER variables of one length, also in COMMON (MESS:
C     EQUIVALENCE (FMTIM(1), FMTR)).
      PROGRAM EQ1
      INTEGER IOP17, KEXIT
      REAL AACUM, RMOVE
      CHARACTER FMTIM(2)*7, FMTR*7, FMTC*7, BUF*7
      COMMON /C1/ IOP17, AACUM
      COMMON /C2/ FMTIM
      EQUIVALENCE (KEXIT, IOP17), (AACUM, RMOVE)
      EQUIVALENCE (FMTIM(1), FMTR), (FMTIM(2), FMTC)
      EQUIVALENCE (BUF, FMTR)
      KEXIT = 4
      RMOVE = 2.5
      FMTR = '(I5)'
      FMTC = '(A)'
      CALL SHOW
      PRINT *, BUF
      END
      SUBROUTINE SHOW
      INTEGER IOP17
      REAL AACUM
      CHARACTER FMTIM(2)*7
      COMMON /C1/ IOP17, AACUM
      COMMON /C2/ FMTIM
      PRINT *, IOP17, AACUM, '[', FMTIM(1), '][', FMTIM(2), ']'
      IOP17 = IOP17 + 1
      END
