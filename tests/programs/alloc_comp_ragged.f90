! Arrays of structures whose elements each own an ALLOCATABLE array of
! structures (ragged data), nested in another structure, as in a list of
! dated series.
module dt_mod
    implicit none
    type :: date
        integer :: month = 0, day = 0
    end type date
    type :: date_vec
        type(date), allocatable :: xx(:)
    end type date_vec
    type :: date_vec_vec
        character(len=4), allocatable :: sym(:)
        type(date_vec), allocatable :: dd(:)
    end type date_vec_vec
contains
    integer function num_obs(v)
        type(date_vec), intent(in) :: v
        num_obs = 0
        if (allocated(v%xx)) num_obs = size(v%xx)
    end function num_obs
    integer function total(dvec)
        type(date_vec), intent(in) :: dvec(:)
        integer :: i
        total = 0
        do i = 1, size(dvec)
            if (num_obs(dvec(i)) > 0) total = total + sum(dvec(i)%xx%day)
        end do
    end function total
end module dt_mod

program t2
    use dt_mod
    implicit none
    type(date_vec_vec) :: dt
    integer :: i, j, n
    allocate (dt%sym(3), dt%dd(3))
    dt%sym = ['ab  ', 'cd  ', 'ef  ']
    do i = 1, 3
        n = i + 1
        if (i == 2) cycle
        allocate (dt%dd(i)%xx(n))
        do j = 1, n
            dt%dd(i)%xx(j) = date(i, 10 * i + j)
        end do
    end do
    do i = 1, 3
        print *, dt%sym(i), allocated(dt%dd(i)%xx), num_obs(dt%dd(i))
        if (allocated(dt%dd(i)%xx)) print *, dt%dd(i)%xx%day, dt%dd(i)%xx(1)%month
    end do
    print *, total(dt%dd)
    dt%dd(2)%xx = [date(7, 7)]
    print *, size(dt%dd(2)%xx), dt%dd(2)%xx(1)
    deallocate (dt%dd(1)%xx)
    print *, allocated(dt%dd(1)%xx), total(dt%dd)
end program t2
