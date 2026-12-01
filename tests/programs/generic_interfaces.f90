module ma
    implicit none
    interface describe
        module procedure describe_int
    end interface
    interface area
        module procedure area, area_rect
    end interface
contains
    function describe_int(k) result(s)
        integer, intent(in) :: k
        character(len=20) :: s
        write (s, '(a, i0)') 'integer ', k
    end function describe_int
    real function area(r)
        real, intent(in) :: r
        area = 3.0 * r * r
    end function area
    real function area_rect(w, h)
        real, intent(in) :: w, h
        area_rect = w * h
    end function area_rect
end module ma

module mb
    implicit none
    interface describe
        module procedure describe_real, describe_text
    end interface
    interface clip
        module procedure clip_r
    end interface
contains
    function describe_real(x) result(s)
        real, intent(in) :: x
        character(len=20) :: s
        write (s, '(a, f0.2)') 'real ', x
    end function describe_real
    function describe_text(t, upper) result(s)
        character(len=*), intent(in) :: t
        logical, intent(in), optional :: upper
        character(len=20) :: s
        s = 'text ' // t
        if (present(upper)) then
            if (upper) s = 'TEXT ' // t
        end if
    end function describe_text
    elemental real function clip_r(x, hi)
        real, intent(in) :: x, hi
        clip_r = min(x, hi)
    end function clip_r
end module mb

subroutine show_int(k)
    integer, intent(in) :: k
    print '(a, i0)', 'external int ', k
end subroutine show_int

subroutine show_pair(a, b)
    real, intent(in) :: a, b
    print '(a, 2f6.2)', 'external pair ', a, b
end subroutine show_pair

program more_generics
    use ma
    use mb
    implicit none
    interface show
        subroutine show_int(k)
            integer, intent(in) :: k
        end subroutine show_int
        subroutine show_pair(a, b)
            real, intent(in) :: a, b
        end subroutine show_pair
    end interface show
    real :: v(4) = [1.0, 5.0, 2.0, 9.0]
    print '(a)', describe(42), describe(2.5), describe('abc'), describe('abc', upper=.true.)
    print *, area(2.0), area(2.0, 3.0), area(h=4.0, w=0.5)
    print *, clip(v, 3.0)
    print *, clip(10.0, 4.0)
    call show(7)
    call show(1.5, 2.25)
end program more_generics
