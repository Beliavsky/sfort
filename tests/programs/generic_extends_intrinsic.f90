module m
    implicit none
    interface repeat
        module procedure repeat_int
    end interface repeat
    interface sqrt
        module procedure sqrt_int
    end interface sqrt
contains
    function repeat_int(i, n) result(v)
        integer, intent(in) :: i, n
        integer :: v(n)
        v = i
    end function repeat_int
    real function sqrt_int(i)
        integer, intent(in) :: i
        sqrt_int = sqrt(real(i))
    end function sqrt_int
end module m

program t10
    use m
    implicit none
    print *, repeat(7, 3), repeat('ab', 3), len(repeat('x', 5))
    print *, sqrt(16), sqrt(2.0), sqrt(9d0)
end program t10
