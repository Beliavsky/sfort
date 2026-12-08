program p
integer :: k[*]
k = 1
call co_broadcast(k, 2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_broadcast_image.f90:4:22: error: image 2 does not exist: sfort runs one image
