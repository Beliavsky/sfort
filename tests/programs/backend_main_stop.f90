! A main program's RETURN statements (not standard Fortran; gfortran ends the
! program): the backend leaves out one just before END, writes others as STOP.
program main_ends
    implicit none
    integer :: n
    n = 3
    call show(n)
    if (n > 2) then
        print *, 'done early'
        return
    end if
    print *, 'not reached'
    return
contains
    subroutine show(k)
        integer, intent(in) :: k
        print *, 'k =', k
        return
    end subroutine show
end program main_ends
! EMIT-CONTAINS: print *, 'done early'
! EMIT-CONTAINS: stop
! EMIT-LACKS: return
