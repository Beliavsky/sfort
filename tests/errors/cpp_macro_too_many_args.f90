program p
#define F(a) a
print *, F(1, 2)
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_macro_too_many_args.f90:3:1: error: macro "F" passed 2 arguments, but takes just 1
