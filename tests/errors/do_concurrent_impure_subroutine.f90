program p
integer :: i
real :: a(3)
do concurrent (i = 1:3)
  call random_number(a(i))
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_impure_subroutine.f90:5:3: error: "random_number" is not pure, so a DO CONCURRENT construct cannot call it
