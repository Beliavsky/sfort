program p
real :: f, x
f(x) = x*x + 1
print *, f(2.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_stmt_function.f90:3:1: error: "f" is not an array (if this is a statement function, those are not supported yet)
