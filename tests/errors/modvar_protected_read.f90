module m
    implicit none
    integer, protected :: n = 0
end module m
program p
    use m
    read *, n
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: modvar_protected_read.f90:7:13: error: "n" is PROTECTED, so only its module can change it
