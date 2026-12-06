program p
real, contiguous, pointer :: a(:)
real, target :: b(10)
a => b(::2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: contiguous_strided_target.f90:4:8: error: CONTIGUOUS pointer "a" cannot point to a section with strides, which is not contiguous
