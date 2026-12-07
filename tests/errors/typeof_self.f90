program p
implicit none
typeof(y) :: y
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: typeof_self.f90:3:1: error: "y" cannot be declared with TYPEOF or CLASSOF of itself
