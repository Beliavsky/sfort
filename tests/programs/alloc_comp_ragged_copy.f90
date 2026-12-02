! Copies of arrays of structures with ALLOCATABLE components are deep, for
! whole arrays, elements and arrays built from constructors.
module m
    implicit none
    type :: date
        integer :: month = 0, day = 0
    end type date
    type :: date_vec
        type(date), allocatable :: xx(:)
    end type date_vec
    type :: dvv
        type(date_vec), allocatable :: dd(:)
    end type dvv
contains
    subroutine grow(v, d)
        type(date_vec), intent(inout) :: v
        type(date), intent(in) :: d
        if (.not. allocated(v%xx)) allocate (v%xx(0))
        v%xx = [v%xx, d]
    end subroutine grow
    subroutine show(vs)
        type(date_vec), intent(in) :: vs(:)
        integer :: i
        do i = 1, size(vs)
            if (allocated(vs(i)%xx)) then
                print *, i, size(vs(i)%xx), vs(i)%xx%day
            else
                print *, i, 'none'
            end if
        end do
    end subroutine show
end module m

program t3
    use m
    implicit none
    type(dvv) :: a, b
    type(date_vec) :: fixed(3)
    type(date_vec), allocatable :: av(:)
    integer :: i
    allocate (a%dd(2))
    call grow(a%dd(1), date(1, 5))
    call grow(a%dd(1), date(1, 6))
    call grow(a%dd(2), date(2, 9))
    b = a
    b%dd(1)%xx(1)%day = 99
    call show(a%dd)
    call show(b%dd)
    a%dd(2) = a%dd(1)
    a%dd(1)%xx(2)%day = -1
    call show(a%dd)
    call grow(fixed(2), date(3, 3))
    fixed(3) = fixed(2)
    call show(fixed)
    allocate (av(2))
    av(2)%xx = [date(4, 4), date(4, 5)]
    av = [av, fixed(2)]
    call show(av)
    do i = 1, size(av)
        if (allocated(av(i)%xx)) av(i)%xx%month = 10 * i
    end do
    print *, av(2)%xx%month, av(3)%xx%month
end program t3
