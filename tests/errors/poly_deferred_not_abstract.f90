module m
    implicit none
    type :: a
    contains
        procedure(f), deferred :: g
    end type a
    abstract interface
        subroutine f(x)
            import :: a
            class(a), intent(in) :: x
        end subroutine f
    end interface
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: poly_deferred_not_abstract.f90:5:35: error: a type with a DEFERRED binding must be ABSTRACT
