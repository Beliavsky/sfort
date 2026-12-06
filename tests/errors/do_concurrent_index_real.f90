program p
real :: x
integer :: a(3)
do concurrent (x = 1:3)
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_index_real.f90:4:16: error: the DO CONCURRENT index "x" must be a scalar INTEGER
