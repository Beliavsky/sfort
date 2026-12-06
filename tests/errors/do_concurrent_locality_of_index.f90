program p
integer :: i, a(3)
do concurrent (i = 1:3) local(i)
  a(i) = i
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_locality_of_index.f90:3:31: error: the index "i" cannot be in a locality specifier
