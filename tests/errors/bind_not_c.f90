module m
contains
subroutine s() bind(fortran)
end subroutine s
end module m
! EXPECT-EXIT: 1
! EXPECT-STDERR: bind_not_c.f90:3:21: error: expected BIND(C), found "fortran"
