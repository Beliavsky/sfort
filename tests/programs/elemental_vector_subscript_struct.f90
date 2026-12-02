module m
    implicit none
    type :: date
        integer :: y = 0
    end type date
    interface operator(/=)
        module procedure ne
    end interface
contains
    elemental logical function ne(a, b)
        type(date), intent(in) :: a, b
        ne = a%y /= b%y
    end function ne
end module m

program t26
    use m
    implicit none
    type(date) :: v(6)
    integer :: ipos(6), i, n
    v%y = [3, 1, 3, 2, 1, 4]
    ipos(1) = 1
    n = 1
    do i = 2, size(v)
        if (all(v(i) /= v(ipos(:n)))) then
            n = n + 1
            ipos(n) = i
        end if
    end do
    print *, n, ipos(:n), v(ipos(:n)) /= v(1)
end program t26
