module m
    implicit none
    type :: tod
        integer :: hour = 0, minute = 0
    end type tod
    interface operator(>)
        module procedure gt_tod
    end interface
contains
    elemental logical function gt_tod(a, b)
        type(tod), intent(in) :: a, b
        gt_tod = a%hour * 60 + a%minute > b%hour * 60 + b%minute
    end function gt_tod
    elemental function min_time(t1, t2) result(tmin)
        type(tod), intent(in) :: t1, t2
        type(tod) :: tmin
        tmin = merge(t1, t2, t2 > t1)
    end function min_time
    subroutine show(t)
        type(tod), intent(in) :: t
        print *, t%hour, t%minute
    end subroutine show
end module m

program t19
    use m
    implicit none
    type(tod) :: a, b
    a = tod(9, 30)
    b = tod(8, 45)
    print *, min_time(a, b), min_time(b, a)
    call show(merge(a, b, .true.))
    call show(merge(fsource=a, tsource=b, mask=a > b))
end program t19
