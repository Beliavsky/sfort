program p
implicit none
real :: x(3)
typeof(x(1)) :: y
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: typeof_expression.f90:4:9: error: TYPEOF and CLASSOF of anything but a name are not supported yet
