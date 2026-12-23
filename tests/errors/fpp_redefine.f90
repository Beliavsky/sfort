program p
#define A 1
#define A 2
end program p
! SFORT-OPTIONS: -std=f2028
! EXPECT-EXIT: 1
! EXPECT-STDERR: fpp_redefine.f90:3:2: error: macro "A" redefined differently
