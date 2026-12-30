! Old-style initialization in a type declaration, integer n /1/ (a GNU
! extension gfortran accepts by default), as DATA: scalars, arrays with
! repeats and one value for every element, each intrinsic type, and the
! SAVE it implies; and GNU's exponent letter Q of REAL(16) literals.
program old_style_initialization
    integer*8 j/-20/, k/20/
    integer a(5) /1, 2*3, 2*-1/, b(4) /4*7/
    real x(3) /1, 2.5, 3/, y /2/
    character*3 c /'abc'/, d(2) /'xy', 'z'/
    logical l(2) /.true., .false./
    complex z /(1.0, 2.0)/
    double precision q /1.0q0/
    real*16 h /2.5Q0/
    print *, j, k, a, b
    print *, x, y
    print *, c, d, l, z
    print *, q, h, 1.5q0, kind(1.5q0), -2.0Q-3
    call sub
    call sub
end program old_style_initialization

subroutine sub
    integer n /0/
    n = n + 1
    print *, 'call', n
end subroutine sub
! EMIT-CONTAINS: integer, parameter :: a(5) = [integer :: 1, 3, 3, -1, -1], b(4) = 7
! EMIT-CONTAINS: integer, save :: n = 0
