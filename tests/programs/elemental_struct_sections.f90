module m
    implicit none
    type :: date
        integer :: y = 0, d = 0
    end type date
    interface operator(>)
        module procedure gt
    end interface
contains
    elemental logical function gt(a, b)
        type(date), intent(in) :: a, b
        gt = a%y * 400 + a%d > b%y * 400 + b%d
    end function gt
    logical function ascending(vec)
        type(date), intent(in) :: vec(:)
        integer :: n
        n = size(vec)
        ascending = .true.
        if (n < 2) return
        ascending = all(vec(2:) > vec(:n - 1))
    end function ascending
end module m

program t20
    use m
    implicit none
    type(date) :: v(4)
    v = [date(2000, 5), date(2000, 9), date(2001, 1), date(2002, 3)]
    print *, ascending(v), ascending(v(4:1:-1)), v(2:4) > v(1:3), v(1:4:2) > v(2:4:2)
end program t20
