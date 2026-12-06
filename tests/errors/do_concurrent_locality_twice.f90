program p
integer :: i, a(3)
real :: t
do concurrent (i = 1:3) local(t) shared(t)
  a(i) = i
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_locality_twice.f90:4:41: error: "t" is given more than one locality
