! PAUSE (deleted in F95, accepted as gfortran does): the code and a prompt
! on standard error, then a line of input; "go" resumes, and anything else,
! here the end of the input, ends the program with status 0.
program pause_statement
    implicit none
    integer :: i
    do i = 1, 3
        print *, 'step', i
        if (i == 1) pause 'first'
        if (i == 2) pause 7
    end do
    print *, 'not reached'
end program pause_statement
