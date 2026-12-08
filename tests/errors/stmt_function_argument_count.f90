program p
real :: f, x
f(x) = x + 1
print *, f(1.0, 2.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: stmt_function_argument_count.f90:4:10: error: statement function "f" takes 1 arguments, not 2
