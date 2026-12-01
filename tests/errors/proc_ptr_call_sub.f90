module m
    implicit none
    abstract interface
        real function rf(x)
            real, intent(in) :: x
        end function rf
    end interface
contains
    real function sq(x)
        real, intent(in) :: x
        sq = x * x
    end function sq
end module m
program p
    use m
    implicit none
    procedure(rf), pointer :: f
    f => sq
    call f(2.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: proc_ptr_call_sub.f90:19:5: error: "f" is a function; use it in an expression, not with CALL
