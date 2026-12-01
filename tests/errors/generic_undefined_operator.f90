program p
    implicit none
    real :: a = 1, b = 2
    print *, a .cross. b
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_undefined_operator.f90:4:16: error: operator .cross. is not defined; it needs an INTERFACE OPERATOR(.cross.) block
