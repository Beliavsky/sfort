! SFORT-OPTIONS: --keep-if-constructs
! With --keep-if-constructs an IF construct of one statement stays a
! construct (by default it is written as an IF statement).
program keep_ifs
    implicit none
    integer :: k
    k = 3
    if (k > 1) then
        print *, 'big'
    end if
end program keep_ifs
! EMIT-CONTAINS: if (k > 1) then
! EMIT-LACKS: if (k > 1) print
