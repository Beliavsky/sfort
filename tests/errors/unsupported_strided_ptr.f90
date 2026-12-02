program p
real, target :: t(6) = [1, 2, 3, 4, 5, 6]
real, pointer :: q(:)
q => t(1:6:2)
print *, q
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: unsupported_strided_ptr.f90:4:6: error: a pointer to a section that is not contiguous (with strides) is not supported yet
