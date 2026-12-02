program p
integer :: a, b
common /c/ a, b
a = 1; b = 2
call s
end program p
subroutine s
integer :: a, b
common /c/ a, b
print *, a + b
end subroutine s
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_common.f90:3:1: error: COMMON statements are not supported yet
