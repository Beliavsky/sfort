program p
implicit none
call s([1, 1], [2, 2])
contains
subroutine s(l, h)
integer, intent(in) :: l(2), h(2)
real :: w(l:h)
w = 0
end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_bounds_dummy.f90:7:11: error: array bounds of a declaration need a size known at compile time (an array constructor or an explicit-shape array)
