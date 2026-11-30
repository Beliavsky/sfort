program p
    implicit none
    real :: x
    x = 1.0
    call cpu_time(x + 1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: call_expression_argument.f90:5:21: error: this argument must be a variable
