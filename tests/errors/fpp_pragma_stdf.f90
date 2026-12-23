program p
#pragma STDF FENV_ACCESS ON
end program p
! SFORT-OPTIONS: -std=f2028
! EXPECT-EXIT: 1
! EXPECT-STDERR: fpp_pragma_stdf.f90:2:2: error: #pragma STDF is reserved
