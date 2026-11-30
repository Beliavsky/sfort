module opts
    implicit none
contains
    function noisy(x) result(y)
        real(8), intent(in) :: x
        real(8) :: y
        print '(a, f6.2)', 'noisy called with', x
        y = 2 * x
    end function noisy

    pure integer function scaled(x, factor, offset)
        integer, intent(in) :: x
        integer, intent(in), optional :: factor, offset
        scaled = x
        if (present(factor)) scaled = scaled * factor
        if (present(offset)) scaled = scaled + offset
    end function scaled

    pure integer function relay(x, factor)
        integer, intent(in) :: x
        integer, intent(in), optional :: factor
        relay = scaled(x, factor) + scaled(x, offset=1)
    end function relay

    pure real(8) function total(v, w)
        real(8), intent(in) :: v(:)
        real(8), intent(in), optional :: w(:)
        if (present(w)) then
            total = sum(v * w)
        else
            total = sum(v)
        end if
    end function total

    pure real(8) function total_relay(v, w)
        real(8), intent(in) :: v(:)
        real(8), intent(in), optional :: w(:)
        total_relay = total(v, w)
    end function total_relay

    subroutine bounds(v, lo, hi, n)
        real(8), intent(in) :: v(:)
        real(8), intent(out), optional :: lo, hi
        integer, intent(out), optional :: n
        if (present(lo)) lo = minval(v)
        if (present(hi)) hi = maxval(v)
        if (present(n)) n = size(v)
    end subroutine bounds

    subroutine clear(v, value)
        real(8), intent(out), optional :: v(:)
        real(8), intent(in), optional :: value
        real(8) :: c
        c = 0
        if (present(value)) c = value
        if (present(v)) v = c
    end subroutine clear
end module opts

program optional_demo
    use opts
    implicit none
    real(8) :: v(4), a, b
    integer :: n
    v = [3d0, 1d0, 4d0, 1.5d0]
    a = noisy(1.5d0) + noisy(2d0)
    print *, a
    print *, scaled(5), scaled(5, 3), scaled(5, offset=2), scaled(5, 3, 2), scaled(offset=1, x=5)
    print *, relay(5), relay(5, 10)
    print *, total(v), total(v, [1d0, 0d0, 0d0, 1d0]), total_relay(v), total_relay(v, v)
    call bounds(v, a, b, n)
    print *, a, b, n
    a = -1
    call bounds(v, hi=b)
    print *, a, b
    call bounds(v, n=n)
    print *, n
    call clear(v, 7d0)
    print *, v
    call clear(v)
    print *, v
    call clear(value=2d0)
    print *, v
end program optional_demo
