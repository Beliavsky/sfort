program p
#bogus 1
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_invalid_directive.f90:2:2: error: invalid preprocessing directive #bogus
