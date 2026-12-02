program p
real(8) :: x = 10
print *, fraction(x), exponent(x), scale(x, 2), nearest(x, 1d0), spacing(x), rrspacing(x), set_exponent(x, 1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_fp_model.f90:3:10: error: the intrinsic function "fraction" is not supported yet
