module m
    implicit none
    abstract interface
        real function rf(x)
            real, intent(in) :: x
        end function rf
    end interface
contains
    integer function twice(n)
        integer, intent(in) :: n
        twice = 2 * n
    end function twice
    real function apply(f, x)
        procedure(rf) :: f
        real, intent(in) :: x
        apply = f(x)
    end function apply
end module m
program p
    use m
    implicit none
    print *, apply(twice, 1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: proc_arg_mismatch.f90:22:20: error: the interface of "twice" does not match that of argument "f" of "apply"
