program p
integer :: es
call execute_command_line('echo hi', exitstat=es)
print *, es
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_execute_command_line.f90:3:1: error: the intrinsic subroutine "execute_command_line" is not supported yet
