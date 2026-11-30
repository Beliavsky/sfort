module m
    implicit none
contains
    pure integer function f(x, y)
        integer, intent(in) :: x
        integer, intent(in), optional :: y
        f = x + y
    end function f
end module m
program p
    use m
    print *, f(1, 2)
    print *, f(1)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: impure_absent_read.f90:7:15: error: OPTIONAL argument "y" is not present
