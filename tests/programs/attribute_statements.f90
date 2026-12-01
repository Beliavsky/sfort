module consts
    implicit none
    integer :: npts
    real(8) :: pi
    parameter (npts = 5, pi = 3.14159265358979d0)
    real(8) :: table
    dimension table(npts)
    save
end module consts

module counters
    implicit none
contains
    integer function next_id()
        integer :: last
        save last
        next_id = 0
    end function next_id
end module counters

program attribute_statements
    use consts
    implicit none
    integer :: i, n, m
    real :: x, w
    parameter (n = 4)
    parameter (m = n * 3)
    dimension x(n), w(m)
    integer :: grid
    allocatable :: grid(:, :)
    intrinsic :: sqrt, abs
    do i = 1, n
        x(i) = sqrt(real(i))
    end do
    w = 1.5
    print *, n, m, size(x), size(w), x
    allocate (grid(2, n))
    grid = 7
    print *, shape(grid), sum(grid)
    table = [(pi * i, i = 1, npts)]
    print *, npts, table(npts)
    print *, count_calls(), count_calls(), count_calls()
    call stats([1.0, 2.0, 3.0, 4.0], i)
    print *, i
contains
    integer function count_calls()
        integer :: calls = 0
        save
        calls = calls + 1
        count_calls = calls
    end function count_calls

    subroutine stats(v, k)
        real :: v
        integer :: k
        dimension v(:)
        intent(in) :: v
        intent(out) :: k
        k = size(v)
    end subroutine stats
end program attribute_statements
