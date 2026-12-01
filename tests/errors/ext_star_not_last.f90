subroutine s(a)
    real, intent(in) :: a(*, 3)
end subroutine s
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_star_not_last.f90:2:25: error: only the last bound of "a" can be *
