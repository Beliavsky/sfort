module m
    implicit none
    type :: date
        integer :: y = 0
    end type date
contains
    elemental function to_date(i) result(d)
        integer, intent(in) :: i
        type(date) :: d
        d%y = i
    end function to_date
    elemental integer function to_int(d)
        type(date), intent(in) :: d
        to_int = d%y
    end function to_int
    function twice(v) result(w)
        integer, intent(in) :: v(:)
        integer :: w(size(v))
        w = 2 * v
    end function twice
    subroutine show(dd)
        type(date), intent(in) :: dd(:)
        print *, size(dd), dd%y
    end subroutine show
end module m

program t28
    use m
    implicit none
    type(date) :: a(3)
    a = to_date([4, 5, 6])
    call show(to_date(twice(to_int(a))))
    call show(to_date(to_int(a(3:1:-1)) + 100))
end program t28
