module m
    implicit none
    type :: dt
        integer :: d = 0
    end type dt
    interface operator(<=)
        module procedure le
    end interface
contains
    elemental logical function le(x, y)
        type(dt), intent(in) :: x, y
        le = x%d <= y%d
    end function le
    integer function last_true(t)
        logical, intent(in) :: t(:)
        integer :: i
        last_true = 0
        do i = 1, size(t)
            if (t(i)) last_true = i
        end do
    end function last_true
end module m

program t23
    use m
    implicit none
    type(dt) :: v(4), s
    v = [dt(1), dt(5), dt(2), dt(7)]
    s = dt(4)
    print *, v <= s, s <= v, last_true(v <= s)
end program t23
