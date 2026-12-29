! -finit-integer=, -finit-real=, -finit-logical= and -finit-character=
! give each type its own starting value; -finit-real=inf also gives COMPLEX
! parts infinity.
program finit_values
    implicit none
    integer :: i(2)
    real :: x
    logical :: l
    character(len=3) :: c
    call s()
    print *, i, x, l, c
contains
    subroutine s()
        integer(8) :: j
        real(8) :: y(2)
        logical :: m
        character :: d
        complex :: z
        print *, j, y, m, iachar(d), real(z), aimag(z)
    end subroutine s
end program finit_values
! SFORT-OPTIONS: -finit-integer=-7 -finit-real=-inf -finit-logical=true -finit-character=66
