program p
implicit none
integer :: a(3)
do concurrent (i = 1:3)
  a(i) = 1
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_index_untyped.f90:4:16: error: the DO CONCURRENT index "i" has no type; declare it, or give the type in the header, as in (integer :: i = 1:n)
