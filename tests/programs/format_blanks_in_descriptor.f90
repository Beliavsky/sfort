! Blanks inside an edit descriptor of a run-time format do not count, also
! after the "." and the "E" of Ew.dEe (MATH77's SMESS builds E13. 7E2).
program fb
    implicit none
    character(len=30) :: f
    double precision :: x(2) = [1234.5d0, -0.000123d0]
    f = '(1P,99(E13. 7E2:1X))'
    write (*, f) x
    f = '(F10. 3, 1X, E1 2.4 E 3)'
    write (*, f) x
end program fb
