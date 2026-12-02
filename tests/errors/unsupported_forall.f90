program p
integer :: i, a(4)
forall (i = 1:4) a(i) = i*i
print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_forall.f90:3:1: error: FORALL statements are not supported yet
