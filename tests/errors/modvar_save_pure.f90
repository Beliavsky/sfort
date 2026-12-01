module m
contains
    pure integer function f()
        integer, save :: k
        k = 1
        f = k
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: modvar_save_pure.f90:4:26: error: local variable "k" of pure function "f" cannot have an initializer or SAVE, which would keep its value between calls
