program p
integer :: i, a(4)
do concurrent (i = 1:4)
  a(i) = i*i
end do
print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_do_concurrent.f90:3:4: error: DO CONCURRENT is not supported yet
