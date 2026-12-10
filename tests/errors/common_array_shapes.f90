program p
integer :: a, b(3)
common /c/ a, b
a = 1; b = 2
call s
end program p
subroutine s
integer :: a, b(2)
common /c/ a, b
print *, a + sum(b)
end subroutine s
! EXPECT-EXIT: 1
! EXPECT-STDERR: common_array_shapes.f90:3:15: error: array "b" has a different shape from this object of the COMMON block elsewhere; that is not supported yet
