module m
    implicit none
    type :: date
        integer :: y = 0, d = 0
    end type date
    type :: quote
        type(date) :: date
        real :: strike = 0
        character(len=4) :: kind = ''
    end type quote
    type :: qvec
        type(quote), allocatable :: xx(:)
    end type qvec
    type :: qvv
        character(len=3), allocatable :: sym(:)
        type(qvec), allocatable :: dd(:)
    end type qvv
contains
    subroutine reorder(crit, xx)
        real, intent(in) :: crit(:)
        type(quote), intent(inout) :: xx(:)
        type(quote) :: t
        integer :: i, j
        do i = 2, size(xx)
            do j = i, 2, -1
                if (crit(j - 1) <= crit(j)) exit
                t = xx(j)
                xx(j) = xx(j - 1)
                xx(j - 1) = t
            end do
        end do
    end subroutine reorder
    subroutine sort_groups(xx, i1, i2)
        type(quote), intent(inout), target :: xx(:)
        integer, intent(in) :: i1(:), i2(:)
        type(quote), pointer :: yy(:)
        integer :: j
        do j = 1, size(i1)
            yy => xx(i1(j):i2(j))
            call reorder(yy%strike + 0.001 * yy%date%d, yy)
        end do
    end subroutine sort_groups
    subroutine describe(x)
        type(qvv), intent(in), target :: x
        type(quote), pointer :: z(:)
        integer :: i, n
        do i = 1, size(x%sym)
            z => x%dd(i)%xx
            n = size(z)
            if (n > 0) then
                print *, x%sym(i), n, z(1)%strike, z(n)%kind
            else
                print *, x%sym(i), n
            end if
        end do
    end subroutine describe
end module m

program t35
    use m
    implicit none
    type(quote), target :: q(6)
    type(quote), pointer :: p(:) => null()
    type(qvv) :: v
    integer :: i
    print *, associated(p)
    do i = 1, 6
        q(i) = quote(date(2000, i), real(10 - i), 'c')
    end do
    call sort_groups(q, [1, 4], [3, 6])
    print *, q%strike
    p => q(2:5)
    print *, associated(p), size(p), p(1)%strike, p%date%d
    p(2)%strike = 99
    print *, q(3)%strike
    nullify (p)
    print *, associated(p)
    allocate (v%sym(2), v%dd(2))
    v%sym = ['abc', 'xyz']
    v%dd(1)%xx = [quote(date(1, 1), 5.5, 'put'), quote(date(1, 2), 6.5, 'call')]
    allocate (v%dd(2)%xx(0))
    call describe(v)
end program t35
