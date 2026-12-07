program p
implicit none
print *, sqrt((.false. ? 4.0 : .nil.))
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: nil_outside_call.f90:3:32: error: .NIL. can only be an alternative of a conditional argument in a CALL statement
