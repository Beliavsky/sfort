module m
    implicit none
    integer, protected :: n = 0
end module m
program p
    use m
    n = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: modvar_protected_assign.f90:7:5: error: "n" is PROTECTED, so only its module can change it
