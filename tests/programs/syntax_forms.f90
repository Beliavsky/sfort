! Free-form details: continuation, comments, semicolons, case, END forms.
PROGRAM Syntax_Forms
  IMPLICIT NONE
  INTEGER :: Total, i ; DOUBLE PRECISION :: X
  Total = 1 + &
          2 + &   ! a comment after a continuation
          3
  x = 1.5d0 &
      & * 2
  write (*, *) 'total', TOTAL, X
  write (unit=*, fmt=*) 'unit and fmt keywords'
  WRITE(*,*)
  do i = 1, 3; Total = Total + i; end do
  print *, 'semicolons', total
  print *, 'a long &
           &string', 'and two'
  if (total .GE. 12) THEN; print *, 'ge'; ENDIF
end
