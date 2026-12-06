program p
enum
  enumerator :: a
end enum
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_no_bindc.f90:2:5: error: an ENUM needs BIND(C), as in ENUM, BIND(C)
