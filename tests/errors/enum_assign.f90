program p
enum, bind(c)
  enumerator :: a
end enum
a = 2
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_assign.f90:5:1: error: cannot assign to PARAMETER "a"
