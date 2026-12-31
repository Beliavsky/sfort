C SFIX-OPTIONS: --prune --context prune_library_main.for
C     A library pruned for the program in another file (--context, here
C     fixed form too): its units count in what is reached, but only this
C     file is changed. The file's first comments, before a blank line,
C     stay with the file when its first procedure goes.

C     FIRST: not called.
      SUBROUTINE FIRST
      PRINT *, 'FIRST'
      END

C     SECOND: called by the program.
      SUBROUTINE SECOND(X)
      REAL X
      X = THIRD(X) + 1.0
      END

C     THIRD: called by SECOND.
      REAL FUNCTION THIRD(X)
      REAL X
      THIRD = 2.0*X
      END

C     FOURTH: not called; its continued header goes too.
      SUBROUTINE FOURTH(A,
     *                  B)
      REAL A, B
      A = B
      END
