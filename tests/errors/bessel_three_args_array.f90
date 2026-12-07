program p
print *, bessel_jn(0, 2, [1.0, 2.0])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: bessel_three_args_array.f90:2:26: error: the arguments of the three-argument BESSEL_JN must be scalars
