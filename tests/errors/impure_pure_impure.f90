module m
contains
    pure impure function f(x)
        integer, intent(in) :: x
        integer :: f
        f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: impure_pure_impure.f90:3:5: error: a function cannot be both PURE (or SIMPLE) and IMPURE
