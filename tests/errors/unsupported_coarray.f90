program p
integer :: a[*]
a = this_image()
print *, a, num_images()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_coarray.f90:2:13: error: coarrays are not supported
