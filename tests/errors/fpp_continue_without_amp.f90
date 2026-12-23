program p
#define K(a) a
    print *, K(1,
               2)
end program p
! SFORT-OPTIONS: -std=f2028
! EXPECT-EXIT: 1
! EXPECT-STDERR: fpp_continue_without_amp.f90:3:1: error: the arguments of a macro call continue on the next line without "&"
