program p
integer :: x[*]
x = 1
x[2] = 7
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_image_two.f90:4:2: error: image 2 does not exist: sfort runs one image
