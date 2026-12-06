program p
enum, bind(c)
  enumerator :: a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_missing_end.f90:4:1: error: missing END ENUM
