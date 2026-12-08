program p
#ifndef WIDTH
#error WIDTH must be defined
#endif
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_error.f90:3:2: error: #error WIDTH must be defined
