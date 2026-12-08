module m
contains
subroutine s() bind(c) bind(c)
end subroutine s
end module m
! EXPECT-EXIT: 1
! EXPECT-STDERR: bind_twice.f90:3:24: error: BIND is given twice
