program p
integer :: k
assign 10 to k
go to k
10 print *, 'ok'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_assigned_goto.f90:3:1: error: ASSIGN and assigned GO TO are not supported
