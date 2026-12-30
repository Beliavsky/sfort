! SFORT-OPTIONS: --partial
! --partial: sfort rejects SHOW_BIG (INTEGER kind 16), and so the program
! when run; with --emit-fortran it writes Fortran for the rest, SHOW_BIG and
! OTHER (which uses the rejected module BIGM) copied as written, modules
! before the other units, procedures after.
module bigm
    implicit none
contains
    subroutine show_big(n)
        integer, intent(in) :: n
        integer(kind=16) :: big
        big = 10_16**30 + n
        print *, big
    end subroutine show_big
end module bigm

module smallm
    implicit none
contains
    real function twice(x)
        real, intent(in) :: x
        twice = 2*x
    end function twice
end module smallm

program backend_partial
    use smallm, only: twice
    implicit none
    print *, twice(2.0)
    call other()
end program backend_partial

subroutine other()
    use bigm, only: show_big
    implicit none
    call show_big(3)
end subroutine other
! EXPECT-EXIT: 1
! EXPECT-STDERR: backend_partial.f90:11:22: error: INTEGER kind 16 is not supported; sfort has INTEGER kinds 1, 2, 4 and 8
! EMIT-CONTAINS: ! sfort --partial: copied as written (sfort rejects it).
! EMIT-CONTAINS: integer(kind=16) :: big
! EMIT-CONTAINS: function twice(x) result(twice_res)
! EMIT-CONTAINS: external :: other
! EMIT-CONTAINS: use bigm, only: show_big
