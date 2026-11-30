program p
end program p
module m
end module m
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_modafter.f90:3:1: error: modules must come before the main program
