module m
    implicit none
contains
    subroutine s(g)
        external g
        call g(x=1.0)
    end subroutine s
end module m
program p
    use m
    implicit none
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_dummy_keyword.f90:6:16: error: keyword arguments need an explicit interface
