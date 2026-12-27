! -Wunreachable: the first statement after a RETURN, STOP, ERROR STOP,
! GO TO, arithmetic IF, EXIT or CYCLE in its statement list, with no label
! (a labeled one may be a branch target). -Wzerotrip: DO loops whose
! constant limits give no iteration, as gfortran's.
! SFORT-OPTIONS: -Wunreachable -Wzerotrip
program warn_unreachable
    implicit none
    integer :: i, k
    k = 1
    do i = 1, 3
        if (i == 2) then
            cycle
            print *, 'after cycle'
        end if
        if (i == 3) exit
    end do
    go to 10
    print *, 'skipped'
10  continue
    do i = 1, 0
        print *, i
    end do
    do i = 5, 1, -1
        k = k + i
    end do
    do i = 1, 5, -1
        print *, i
    end do
    call sub(k)
contains
    subroutine sub(n)
        integer, intent(in) :: n
        if (n > 100) then
            return
            print *, 'after return'
        end if
        print *, n
        stop
        print *, 'after stop'
    end subroutine sub
end program warn_unreachable
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unreachable.f90:13:13: warning: this statement cannot be reached: it follows a CYCLE and has no label [-Wunreachable]
! (Then:)
! warn_unreachable.f90:18:5: warning: this statement cannot be reached: it follows a GO TO and has no label [-Wunreachable]
! warn_unreachable.f90:20:5: warning: DO loop will be executed zero times [-Wzerotrip]
! warn_unreachable.f90:26:5: warning: DO loop will be executed zero times [-Wzerotrip]
! warn_unreachable.f90:35:13: warning: this statement cannot be reached: it follows a RETURN and has no label [-Wunreachable]
! warn_unreachable.f90:39:9: warning: this statement cannot be reached: it follows a STOP and has no label [-Wunreachable]
