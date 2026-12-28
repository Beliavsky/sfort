! gfortran 17 and 16.2: an integer power 2**f(), with a function reference
! as the exponent, calls f three times (4**f() and (-2)**f(), four
! times), so a function with a side effect gives a wrong value: here f
! returns 2 on its first call, and 2**f() should be 4. A function reference
! is evaluated once (F2018 10.1.7 allows leaving it out where its value is
! not needed, not evaluating it again). Expected: 4 1.
program gfortran_power_call_repeated
implicit none
integer :: calls = 0, k
k = 2**f()
print *, k, calls
contains
integer function f()
calls = calls + 1
f = calls + 1
end function f
end program gfortran_power_call_repeated
