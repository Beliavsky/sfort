program p
#define F(a, b) a + b
print *, F(1)
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_macro_too_few_args.f90:3:1: error: macro "F" requires 2 arguments, but only 1 given
