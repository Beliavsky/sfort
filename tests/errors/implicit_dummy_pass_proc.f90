module m
    implicit none
contains
    subroutine s(g, h)
        external g, h
        call g(h)
    end subroutine s
end module m
program p
    use m
    implicit none
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_dummy_pass_proc.f90:6:16: error: passing a procedure through an implicit interface is not supported yet
