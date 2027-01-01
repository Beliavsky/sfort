! SFORT-OPTIONS: -ffixed-form
C     Two features of FORTRAN 66 and 77 that Fortran 95 deleted, as old
C     libraries (NSWC) use them: Hollerith edit descriptors in FORMAT
C     statements, nHtext, which become quoted strings (also one that goes
C     on in a continuation line, with the blanks up to column 72, and one
C     with an apostrophe); and ASSIGN with the assigned GO TO, which
C     becomes an INTEGER assignment of the label and SELECT CASE over the
C     GO TO's list of labels.
      PROGRAM F77HA
      INTEGER I, NEXT, K
      WRITE (*, 200) 5
  200 FORMAT (6H X.Y =, I3)
      WRITE (*, 210)
  210 FORMAT (5H A.B./11H IT'S DONE.,2X,4HEND./1X,
     *        35H A HOLLERITH THAT SPANS TWO LINES, 
     *        ,2HOK)
      WRITE (*, 230) 9
  230 FORMAT (1X, 60HA HOLLERITH CUT AT COLUMN 72                       
     *123456789, I2)
      WRITE (*, 220) 'quoted', 7
  220 FORMAT (A, 4H N= ,I2, 3H [], 2H<>)
      DO 50 I = 1, 4
         IF (I .EQ. 1) ASSIGN 10 TO NEXT
         IF (I .EQ. 2) ASSIGN 20 TO NEXT
         IF (I .GE. 3) ASSIGN 30 TO NEXT
         GO TO NEXT, (10, 20, 30)
   10    PRINT *, 'ten'
         GO TO 50
   20    PRINT *, 'twenty'
         GO TO 50
   30    PRINT *, 'thirty', I
   50 CONTINUE
      ASSIGN 40 TO K
      GO TO K (40)
   40 CALL STEPS(3)
      END

      SUBROUTINE STEPS(N)
      INTEGER N, J, LBL
      J = 0
      ASSIGN 100 TO LBL
  100 J = J + 1
      IF (J .GE. N) ASSIGN 200 TO LBL
      GO TO LBL, (100, 200)
  200 PRINT *, 'steps', J
      END
! EMIT-CONTAINS: select case (next)
! EMIT-CONTAINS: next = 10
! EMIT-CONTAINS: "(' X.Y =', i3)"
! EMIT-LACKS: 6H
