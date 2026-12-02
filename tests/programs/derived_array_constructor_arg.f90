module m
    implicit none
    type :: date
        integer :: y = 0
    end type date
contains
    subroutine copy_dates(xx, yy)
        type(date), intent(in) :: xx(:)
        type(date), intent(out), allocatable :: yy(:)
        yy = xx
    end subroutine copy_dates
    function union(xx, yy) result(zz)
        type(date), intent(in) :: xx(:), yy(:)
        type(date), allocatable :: zz(:)
        call copy_dates([xx, yy], zz)
    end function union
end module m

program t25
    use m
    implicit none
    type(date) :: a(2), b(1)
    type(date), allocatable :: c(:)
    a = [date(1), date(2)]
    b = [date(5)]
    c = union(a, b)
    print *, size(c), c%y
    call copy_dates([b, date(7), a], c)
    print *, size(c), c%y
end program t25
