program p
integer :: i
real, allocatable :: w(:)
real :: a(3)
do concurrent (i = 1:3) local(w)
  w = [real :: i, i]
  a(i) = sum(w)
end do
print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_local_allocatable.f90:5:31: error: the ALLOCATABLE variable "w" cannot be LOCAL or LOCAL_INIT
