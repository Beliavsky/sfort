program p
implicit none
typeof(f) :: y
y = 1
contains
real function f()
f = 1
end function f
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: typeof_procedure.f90:3:1: error: "f" must be declared before TYPEOF(f) or CLASSOF(f)
