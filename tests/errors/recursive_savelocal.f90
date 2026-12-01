module m
contains
    recursive integer function f(n) result(r)
        integer, intent(in) :: n
        integer, save :: calls
        r = n
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: recursive_savelocal.f90:5:26: error: local variable "calls" of recursive function "f" cannot have an initializer or SAVE yet
