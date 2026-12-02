module m
    implicit none
    type :: date
        integer :: y = 0, d = 0
    end type date
    type :: dtime
        type(date) :: date
        integer :: h = 0
    end type dtime
contains
    elemental integer function ymd(x)
        type(date), intent(in) :: x
        ymd = x%y * 1000 + x%d
    end function ymd
    subroutine show(iv)
        integer, intent(in) :: iv(:)
        print *, size(iv), iv
    end subroutine show
end module m

program t24
    use m
    implicit none
    type(dtime) :: xx(3)
    xx(1)%date = date(2000, 5)
    xx(2)%date = date(2001, 6)
    xx(3)%date = date(2002, 7)
    call show(ymd(xx%date))
    print *, ymd(xx%date) + 1
end program t24
