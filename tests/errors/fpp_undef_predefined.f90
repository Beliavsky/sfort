program p
#undef __LINE__
end program p
! SFORT-OPTIONS: -std=f2028
! EXPECT-EXIT: 1
! EXPECT-STDERR: fpp_undef_predefined.f90:2:2: error: the predefined macro "__LINE__" cannot be undefined
