! Comment lines with no letter or digit (of dashes, stars, ...) left out, or
! a blank line between two comment paragraphs; a signed operand of a
! relational or logical operator written without parentheses, x < -37.0
! (still a*(-b) and y - (-x)).
!------------------------
! Rules and signs.
!------------------------
program backend_rule_comments
  implicit none
  real :: x, y
  integer :: i
  !****
  x = -40.0
  y = 2.0
  !========
  ! First paragraph.
  !------
  ! Second paragraph.
  if (x < (-37.0)) print *, 'below', x*(-y), y - (-x), -x + y
  if (x == -40.0 .and. y > -1.0) print *, max(-x, -y), [-1.0, -x]
  i = -3
  print *, 2**(-i), i < -2
end program backend_rule_comments
! EMIT-CONTAINS: if (x < -37.0) print *, 'below', x * (-y), y - (-x), -x + y
! EMIT-CONTAINS: if (x == -40.0 .and. y > -1.0) print *, max(-x, -y), [-1.0, -x]
! EMIT-CONTAINS: print *, 2**(-i), i < -2
! EMIT-CONTAINS: ! Second paragraph.
! EMIT-LACKS: !---
! EMIT-LACKS: !***
! EMIT-LACKS: !===
