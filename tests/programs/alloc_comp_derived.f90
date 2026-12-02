! An ALLOCATABLE array of derived type as a component of a structure:
! allocated, assigned, copied deeply and passed to procedures.
module dates
    implicit none
    type :: date
        integer :: month = 0, day = 0, year = 0
    end type date
    type :: date_vec
        character(len=4) :: label = 'none'
        type(date), allocatable :: xx(:)
    end type date_vec
contains
    subroutine fill(dv, n)
        type(date_vec), intent(inout) :: dv
        integer, intent(in) :: n
        integer :: i
        if (allocated(dv%xx)) deallocate (dv%xx)
        allocate (dv%xx(n))
        do i = 1, n
            dv%xx(i) = date(i, 10 + i, 2000 + i)
        end do
    end subroutine fill
    integer function total_days(d)
        type(date), intent(in) :: d(:)
        total_days = sum(d%day)
    end function total_days
end module dates

program t1
    use dates
    implicit none
    type(date_vec) :: a, b
    print *, allocated(a%xx)
    allocate (a%xx(2))
    print *, allocated(a%xx), size(a%xx), a%xx(1)%month, a%xx%year
    a%xx(2)%day = 31
    print *, a%xx(2)
    call fill(a, 3)
    print *, size(a%xx), a%xx(3)%year, total_days(a%xx)
    b = a
    b%xx(1)%month = 12
    print *, a%xx(1)%month, b%xx(1)%month, size(b%xx)
    a%xx = [date(1, 2, 3)]
    print *, size(a%xx), a%xx(1)
    deallocate (a%xx)
    print *, allocated(a%xx), allocated(b%xx)
end program t1
