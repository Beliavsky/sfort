program p
    implicit none
    block
        integer :: t
        t = 1
    end block
    print *, t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: block_var_outside.f90:7:14: error: undeclared variable "t"
