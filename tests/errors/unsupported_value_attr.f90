module m
contains
subroutine s(n)
  integer, value :: n
  n = n + 1
  print *, n
end subroutine s
end module m
program p
use m
integer :: k = 1
call s(k)
print *, k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_value_attr.f90:4:18: error: the VALUE attribute is not supported yet
