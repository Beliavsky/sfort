program p
#if 'a' == 97
#endif
end program p
! SFORT-OPTIONS: -std=f2028
! EXPECT-EXIT: 1
! EXPECT-STDERR: fpp_char_constant.f90:2:2: error: a character constant is not allowed in #if
