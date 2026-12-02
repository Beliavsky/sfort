module m
    implicit none
    type :: date
        integer :: month = 0, day = 0
    end type date
    type :: date_vec
        type(date), allocatable :: xx(:)
    end type date_vec
contains
    function first_days(n) result(d)
        integer, intent(in) :: n
        type(date), allocatable :: d(:)
        integer :: i
        allocate (d(n))
        do i = 1, n
            d(i) = date(i, 1)
        end do
    end function first_days
    function shifted(x, k) result(y)
        type(date), intent(in) :: x(:)
        integer, intent(in) :: k
        type(date) :: y(size(x))
        y = x
        y%day = y%day + k
    end function shifted
    recursive function countdown(n) result(d)
        integer, intent(in) :: n
        type(date), allocatable :: d(:)
        if (n == 0) then
            allocate (d(0))
        else
            d = [countdown(n - 1), date(n, n)]
        end if
    end function countdown
    function union(dvec) result(dates)
        type(date_vec), intent(in) :: dvec(:)
        type(date), allocatable :: dates(:)
        integer :: i
        allocate (dates(0))
        do i = 1, size(dvec)
            if (allocated(dvec(i)%xx)) dates = [dates, dvec(i)%xx]
        end do
    end function union
    subroutine show(d)
        type(date), intent(in) :: d(:)
        print *, size(d), d%month, d%day
    end subroutine show
end module m

program t7
    use m
    implicit none
    type(date), allocatable :: a(:)
    type(date_vec) :: v(3)
    a = first_days(3)
    call show(a)
    call show(first_days(2))
    a = shifted(a, 10)
    call show(a)
    a = shifted(first_days(4), 1)
    print *, sum(a%day)
    call show(countdown(3))
    v(1)%xx = [date(1, 1)]
    v(3)%xx = [date(3, 3), date(3, 4)]
    call show(union(v))
end program t7
