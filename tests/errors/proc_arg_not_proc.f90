module m
    implicit none
    abstract interface
        real function rf(x)
            real, intent(in) :: x
        end function rf
    end interface
contains
    real function apply(f, x)
        procedure(rf) :: f
        real, intent(in) :: x
        apply = f(x)
    end function apply
end module m
program p
    use m
    implicit none
    real :: y
    y = 2
    print *, apply(y, 1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: proc_arg_not_proc.f90:20:20: error: argument "f" of "apply" must be a procedure, not "y"
