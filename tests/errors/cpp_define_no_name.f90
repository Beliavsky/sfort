program p
#define
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_define_no_name.f90:2:2: error: no macro name given in #define directive
