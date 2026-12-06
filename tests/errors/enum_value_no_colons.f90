program p
enum, bind(c)
  enumerator a = 1
end enum
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_value_no_colons.f90:3:16: error: an enumerator with a value requires "::", as in ENUMERATOR :: name = value
