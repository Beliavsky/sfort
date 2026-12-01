program p
    x = 1.5
    print *, x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_default_none.f90:2:5: error: undeclared variable "x" (sfort assumes IMPLICIT NONE; run with --implicit-typing to allow implicit typing)
