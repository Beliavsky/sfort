program p
call s
contains
subroutine s
integer :: i, a(3)
do concurrent (i = 1:3)
  if (i == 2) return
  a(i) = i
end do
end subroutine
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_return.f90:7:15: error: RETURN is not allowed in a DO CONCURRENT construct
