program p
integer :: i
real :: a(3)
a = 1
do concurrent (i = 1:3)
  a(i) = g(a(i))
end do
print *, a
contains
impure elemental real function g(x)
real, intent(in) :: x
g = x + 1
end function
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_impure_elemental.f90:6:10: error: "g" is not pure, so a DO CONCURRENT construct cannot call it
