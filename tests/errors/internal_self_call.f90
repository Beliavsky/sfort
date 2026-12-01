program p
    implicit none
    print *, f(3)
contains
    integer function f(n) result(r)
        integer, intent(in) :: n
        r = 1
        if (n > 0) r = n * f(n - 1)
    end function f
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_self_call.f90:8:28: error: function "f" calls itself, so it must be declared RECURSIVE
