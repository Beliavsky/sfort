program p
implicit none
integer :: i, a(3)
do concurrent (i = 1:3) local(t)
  a(i) = i
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_locality_undeclared.f90:4:31: error: undeclared variable "t"
