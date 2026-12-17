! SFORT-OPTIONS: -ffixed-form
C     A CHARACTER scalar (constant, variable or expression) for an assumed-
C     length CHARACTER array dummy, by sequence association (F2003
C     12.4.1.5), as MATH77 passes message text to DMESS's TEXT(*)*(*); a
C     variable the procedure changes gets its new value.
      PROGRAM CS
      CHARACTER*5 S
      S = 'hello'
      CALL SHOW('abc')
      CALL SHOW(S)
      CALL SHOW(S(2:4) // '!')
      CALL TWO(1, 'xyz')
      CALL SETIT(S)
      PRINT *, S
      END
      SUBROUTINE SHOW(TEXT)
      CHARACTER TEXT(*)*(*)
      PRINT *, LEN(TEXT), '[', TEXT(1), ']'
      END
      SUBROUTINE TWO(N, TEXT)
      INTEGER N
      CHARACTER*(*) TEXT(N)
      PRINT *, N, LEN(TEXT(1)), TEXT(1)
      END
      SUBROUTINE SETIT(TEXT)
      CHARACTER TEXT(*)*(*)
      TEXT(1)(2:3) = 'XY'
      END
