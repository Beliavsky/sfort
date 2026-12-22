! An argument given both by position and by keyword.
program p
    implicit none
    print *, mod(7, a=3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: intrinsic_keyword_twice.f90:4:14: error: argument 1 of MOD is given both by position and by keyword
