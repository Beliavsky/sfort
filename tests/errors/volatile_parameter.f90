program p
integer, volatile, parameter :: i = 1
print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: volatile_parameter.f90:2:33: error: PARAMETER "i" cannot be VOLATILE
