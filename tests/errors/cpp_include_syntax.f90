program p
#include no_such_file.h
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_include_syntax.f90:2:2: error: #include expects "FILENAME" or <FILENAME>
