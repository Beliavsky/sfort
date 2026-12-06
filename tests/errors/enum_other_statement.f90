program p
enum, bind(c)
  integer :: x
end enum
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_other_statement.f90:3:3: error: only ENUMERATOR statements can be inside an ENUM, found "integer"
