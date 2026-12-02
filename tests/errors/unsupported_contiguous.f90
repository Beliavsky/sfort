module m
contains
subroutine s(x)
  real, contiguous, intent(in) :: x(:)
  print *, sum(x)
end subroutine s
end module m
program p
use m
call s([1., 2.])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_contiguous.f90:4:19: error: the CONTIGUOUS attribute is not supported yet
