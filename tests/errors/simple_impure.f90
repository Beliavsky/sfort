program p
implicit none
contains
impure simple subroutine s()
end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: simple_impure.f90:4:1: error: a subroutine cannot be both PURE (or SIMPLE) and IMPURE
