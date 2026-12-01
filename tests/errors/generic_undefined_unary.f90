program p
    implicit none
    logical :: a = .true.
    print *, .neg. a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: generic_undefined_unary.f90:4:14: error: operator .neg. is not defined; it needs an INTERFACE OPERATOR(.neg.) block
