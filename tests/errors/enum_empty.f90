program p
enum, bind(c)
end enum
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_empty.f90:3:1: error: an ENUM must have at least one ENUMERATOR
