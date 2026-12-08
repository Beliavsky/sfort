program p
#include "no_such_file.h"
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_include_missing.f90:2:1: error: cannot find the include file "no_such_file.h"
