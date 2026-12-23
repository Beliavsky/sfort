program p
#define E(x) __VA_ARGS__
end program p
! SFORT-OPTIONS: -std=f2028
! EXPECT-EXIT: 1
! EXPECT-STDERR: fpp_va_args.f90:2:2: error: __VA_ARGS__ can only be in a variadic macro
