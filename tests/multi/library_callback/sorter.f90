! A library that calls a procedure its user supplies, by name (as asa113
! calls CRSWAP): written alone as a module with --allow-undefined, the call
! is of an external procedure, which the program keeps external.
subroutine sort_report(n, x)
    implicit none
    integer, intent(in) :: n
    real, intent(inout) :: x(n)
    integer :: i, j
    real :: t
    do i = 2, n
        t = x(i)
        j = i - 1
        do while (j >= 1)
            if (x(j) <= t) exit
            x(j + 1) = x(j)
            j = j - 1
        end do
        x(j + 1) = t
        call report(i, x(j + 1))
    end do
end subroutine sort_report
