module m
    implicit none
    type :: time_of_day
        integer :: hour = 0, minute = 0, second = 0
    end type time_of_day
contains
    elemental function tod_int(ii) result(tod)
        integer, intent(in) :: ii
        type(time_of_day) :: tod
        tod%second = modulo(ii, 100)
        tod%minute = modulo(ii / 100, 100)
        tod%hour = ii / 10000
    end function tod_int
    elemental function later(t, minutes) result(u)
        type(time_of_day), intent(in) :: t
        integer, intent(in) :: minutes
        type(time_of_day) :: u
        u = t
        u%minute = u%minute + minutes
    end function later
    elemental integer function hhmm(tod) result(ii)
        type(time_of_day), intent(in) :: tod
        ii = tod%hour * 100 + tod%minute
    end function hhmm
end module m

program t8
    use m
    implicit none
    type(time_of_day) :: one, many(3)
    integer :: codes(3) = [93015, 120000, 235959]
    one = tod_int(101112)
    print *, one
    many = tod_int(codes)
    print *, many
    many = later(many, 5)
    print *, many%minute, hhmm(many)
    print *, hhmm(tod_int(codes))
end program t8
