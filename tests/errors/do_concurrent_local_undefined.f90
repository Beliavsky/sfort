program p
integer :: i, a(3)
integer :: t
do concurrent (i = 1:3) local(t)
  if (i > 1) a(i) = t
  t = i
end do
print *, a(2:3)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: do_concurrent_local_undefined.f90:5:14: error: variable "t" is used before it is defined
