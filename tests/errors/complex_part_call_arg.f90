program p
implicit none
complex :: z
z = (1.0, 2.0)
call s(z%re)
contains
subroutine s(x)
real, intent(inout) :: x
x = 2*x
end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_part_call_arg.f90:5:10: error: the complex part designator %re as an actual argument of a subroutine is not supported yet
