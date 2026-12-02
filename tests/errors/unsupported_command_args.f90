program p
print *, command_argument_count()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_command_args.f90:2:10: error: the intrinsic function "command_argument_count" is not supported yet
