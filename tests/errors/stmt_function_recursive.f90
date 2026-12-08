program p
real :: f, x
f(x) = f(x) + 1
print *, f(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: stmt_function_recursive.f90:3:1: error: statement function "f" cannot refer to itself
