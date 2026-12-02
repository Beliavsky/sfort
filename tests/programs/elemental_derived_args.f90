module m
    implicit none
    type :: date
        integer :: month = 0, day = 0
    end type date
    type :: date_vec
        type(date), allocatable :: xx(:)
    end type date_vec
contains
    elemental integer function num_obs(vec) result(n)
        type(date_vec), intent(in) :: vec
        if (allocated(vec%xx)) then
            n = size(vec%xx)
        else
            n = -1
        end if
    end function num_obs
    elemental integer function day_of(d, offset)
        type(date), intent(in) :: d
        integer, intent(in) :: offset
        day_of = d%day + offset
    end function day_of
end module m

program t6
    use m
    implicit none
    type(date_vec) :: v(3), one
    type(date) :: ds(4)
    integer :: i
    v(1)%xx = [date(1, 2), date(1, 3)]
    v(3)%xx = [date(5, 6)]
    print *, num_obs(v), num_obs(v(1)), num_obs(one)
    ds = [(date(i, 10 * i), i = 1, 4)]
    print *, day_of(ds, 1), day_of(ds(2), 100), day_of(ds, [1, 2, 3, 4])
    print *, sum(num_obs(v)), maxval(day_of(ds, 0))
end program t6
