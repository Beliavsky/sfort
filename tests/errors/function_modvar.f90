module m
    implicit none
    integer :: counter
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_modvar.f90:3:5: error: module variables are not supported yet; a module may declare PARAMETER constants
