module m
    implicit none
contains
    subroutine s(f)
        external f
        print *, f(1.0)
    end subroutine s
end module m
program p
    use m
    implicit none
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_dummy_no_type.f90:6:18: error: "f" is used as a function, but it has no type; declare it, as in real, external :: f
