program p
#define 1X 2
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_define_number.f90:2:2: error: macro names must be identifiers
