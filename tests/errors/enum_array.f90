program p
enum, bind(c)
  enumerator :: a(2)
end enum
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_array.f90:3:18: error: an enumerator cannot be an array
