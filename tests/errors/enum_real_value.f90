program p
enum, bind(c)
  enumerator :: a = 1.5
end enum
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_real_value.f90:3:21: error: enumerator "a" must have an INTEGER value
