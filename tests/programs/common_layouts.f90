! SFORT-OPTIONS: -ffixed-form
C     A COMMON block with other objects in other units (LSODE's
C     COMMON /LS0001/ RLS(218), ILS(33) in its save and restore routines,
C     ROWND, ROWNS(210), ... elsewhere): held as a sequence of storage
C     units, each range read as one type.
      PROGRAM CL
      REAL ROWND, ROWNS, H
      INTEGER IOWND, N
      COMMON /LS/ ROWND, ROWNS(3), H, IOWND(2), N
      REAL RSAV(5)
      INTEGER ISAV(3), I
      ROWND = 1.
      DO I = 1, 3
         ROWNS(I) = 10.*I
      END DO
      H = 0.5
      IOWND(1) = 7
      IOWND(2) = 8
      N = 9
      CALL SAVE(RSAV, ISAV)
      PRINT '(5F6.1, 3I3)', RSAV, ISAV
      H = -1.
      N = 0
      CALL REST(RSAV, ISAV)
      PRINT '(F6.1, I3)', H, N
      END
      SUBROUTINE SAVE(RSAV, ISAV)
      REAL RSAV(*), RLS(5)
      INTEGER ISAV(*), ILS(3), I
      COMMON /LS/ RLS, ILS
      DO I = 1, 5
         RSAV(I) = RLS(I)
      END DO
      DO I = 1, 3
         ISAV(I) = ILS(I)
      END DO
      END
      SUBROUTINE REST(RSAV, ISAV)
      REAL RSAV(*), RLS(5)
      INTEGER ISAV(*), ILS(3)
      COMMON /LS/ RLS, ILS
      RLS = RSAV(1:5)
      ILS = ISAV(1:3)
      END
