module m
implicit none
type :: vec(n)
   integer, len :: n
   character(len=n) :: tag = 'x'
end type
end module m
program p
use m
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_default_len_component.f90:5:24: error: component "tag" has a default value, so its bounds and length cannot depend on a LEN type parameter
