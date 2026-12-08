program p
#define F(a) a
print *, F(1, &
  2)
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_macro_args_unterminated.f90:3:11: error: unterminated argument list invoking macro "F" (its arguments must be on one line)
