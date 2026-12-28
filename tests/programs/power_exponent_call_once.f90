! An integer power whose exponent is a function reference calls the function
! once (gfortran 16 and 17 call it three times for 2**f(), four for 4**f()
! and (-2)**f(): see docs/compiler-bugs.md; ifx and lfortran give the output
! in power_exponent_call_once.out).
! BACKEND-SKIP: gfortran calls a function in the exponent of an integer power more than once
program power_exponent_call_once
    implicit none
    integer :: calls, k
    integer(8) :: k8
    calls = 0
    k = 2**f()
    print *, k, calls
    calls = 0
    k = 4**f()
    print *, k, calls
    calls = 0
    k = (-2)**f()
    print *, k, calls
    calls = 0
    k8 = 2_8**f()
    print *, k8, calls
contains
    integer function f()
        calls = calls + 1
        f = calls + 1
    end function f
end program power_exponent_call_once
