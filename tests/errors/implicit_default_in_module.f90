module m
contains
    subroutine s()
        k = 2
    end subroutine s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_default_in_module.f90:4:9: error: undeclared variable "k" (sfort assumes IMPLICIT NONE; run with --implicit-typing to allow implicit typing)
