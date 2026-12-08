program p
#define F(...) 1
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_variadic.f90:2:2: error: variadic macros (...) are not supported: gfortran's preprocessor (cpp in traditional mode) has none
