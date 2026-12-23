! A FORALL's limits are evaluated once, before its first statement (F2018
! 10.2.4.2.2), and only a procedure referenced in its mask or its statements
! must be pure (F2018 C1037, C1038): a function with a side effect may give
! a limit, and runs once. gfortran 16.2 (Windows and CI's Linux) calls it
! three times, giving 6 8 9 12 3 (gfortran 17 is right); ifx 2025 rejects
! the program
! ("Any function referenced in a forall-body-stmt must have the PURE
! attribute"), pointing at the limit.
program gfortran_ifx_forall_limit_function
    implicit none
    integer :: k(2), a(2), b(2), calls
    calls = 0
    k = 0
    forall (integer :: i = 1:limit(k))
        a(i) = k(i)
        b(i) = k(i)
    end forall
    print *, a, b, calls
contains
    integer function limit(k)
        integer, intent(inout) :: k(2)
        k = k + [3, 4]
        calls = calls + 1
        limit = 2
    end function limit
end program gfortran_ifx_forall_limit_function
