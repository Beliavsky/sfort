program p
implicit none
typeof(nothing) :: y
y = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: typeof_undeclared.f90:3:1: error: "nothing" must be declared before TYPEOF(nothing) or CLASSOF(nothing)
