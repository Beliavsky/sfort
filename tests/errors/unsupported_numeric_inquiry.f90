program p
real :: x
print *, huge(x), tiny(x), epsilon(x), digits(x), precision(x), range(x), radix(x), maxexponent(x), minexponent(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_numeric_inquiry.f90:3:85: error: the intrinsic function "maxexponent" is not supported yet
