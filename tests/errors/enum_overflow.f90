program p
enum, bind(c)
  enumerator :: a = 2147483647, b
end enum
print *, b
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_overflow.f90:3:33: error: in a constant expression: INTEGER overflow
