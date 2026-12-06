program p
integer :: i, a(3)
do concurrent (i = 1:3)
  a(i) = f(i)
end do
contains
integer function f(k)
integer :: k
f = k
end function
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_impure_function.f90:4:10: error: "f" is not pure, so a DO CONCURRENT construct cannot call it
