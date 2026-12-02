program p
character(100) :: a
integer :: st
call get_command_argument(0, a, status=st)
print *, st
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_get_command_argument.f90:4:1: error: the intrinsic subroutine "get_command_argument" is not supported yet
