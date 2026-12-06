program p
integer :: i, j, a(3,3)
do concurrent (i = 1:3, j = 1:i)
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_index_in_bounds.f90:3:25: error: the bounds of DO CONCURRENT index "j" cannot use the index "i" of the same header
