program p
sync images (2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_sync_images.f90:2:14: error: image 2 does not exist: sfort runs one image
