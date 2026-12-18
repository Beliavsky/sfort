program p
integer :: k
assign 10 to k
go to k
10 print *, 'ok'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: assigned_goto_no_list.f90:4:8: error: an assigned GO TO without a list of labels is not supported; give them, as in GO TO k, (10, 20)
