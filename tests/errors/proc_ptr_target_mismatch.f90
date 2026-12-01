module m
    implicit none
    abstract interface
        real function rf(x)
            real, intent(in) :: x
        end function rf
    end interface
contains
    real function two(x, y)
        real, intent(in) :: x, y
        two = x + y
    end function two
end module m
program p
    use m
    implicit none
    procedure(rf), pointer :: f
    f => two
    print *, f(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: proc_ptr_target_mismatch.f90:18:10: error: the interface of "two" does not match that of "f"
