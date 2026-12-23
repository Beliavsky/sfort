program p
#define C(x) x ##
end program p
! SFORT-OPTIONS: -std=f2028
! EXPECT-EXIT: 1
! EXPECT-STDERR: fpp_paste_at_end.f90:2:2: error: "##" cannot be at either end of a macro's replacement list
