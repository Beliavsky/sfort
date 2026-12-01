module stats
    implicit none
    type :: sample
        character(len=:), allocatable :: name
        real, allocatable :: x(:)
        integer :: n = 0
    end type sample
    type :: matrix
        real(8), allocatable :: a(:, :)
    end type matrix
contains
    subroutine add_value(s, v)
        type(sample), intent(inout) :: s
        real, intent(in) :: v
        real, allocatable :: tmp(:)
        if (.not. allocated(s%x)) then
            allocate (s%x(4))
        else if (s%n == size(s%x)) then
            allocate (tmp(2 * size(s%x)))
            tmp(1:s%n) = s%x(1:s%n)
            call move_alloc(tmp, s%x)
        end if
        s%n = s%n + 1
        s%x(s%n) = v
    end subroutine add_value

    pure real function mean(s)
        type(sample), intent(in) :: s
        mean = sum(s%x(1:s%n)) / s%n
    end function mean

    function make(name, values) result(s)
        character(len=*), intent(in) :: name
        real, intent(in) :: values(:)
        type(sample) :: s
        s%name = name
        s%x = values
        s%n = size(values)
    end function make

    subroutine resize(v, n)
        integer, allocatable, intent(inout) :: v(:)
        integer, intent(in) :: n
        integer, allocatable :: w(:)
        integer :: i
        allocate (w(n))
        w = 0
        if (allocated(v)) then
            do i = 1, min(n, size(v))
                w(i) = v(i)
            end do
        end if
        call move_alloc(w, v)
    end subroutine resize

    subroutine fresh(v)
        real, allocatable, intent(out) :: v(:)
        print *, 'fresh: allocated on entry?', allocated(v)
        allocate (v(3))
        v = [1.0, 2.0, 3.0]
    end subroutine fresh

    integer function total(v)
        integer, allocatable, intent(in) :: v(:)
        if (allocated(v)) then
            total = sum(v)
        else
            total = -1
        end if
    end function total
end module stats

program alloc_components
    use stats
    implicit none
    type(sample) :: s, t, u
    type(matrix) :: m, m2
    integer, allocatable :: iv(:)
    real, allocatable :: rv(:)
    integer :: i
    print *, allocated(s%x), allocated(s%name), s%n
    s%name = 'temps'
    do i = 1, 10
        call add_value(s, real(i) * 1.5)
    end do
    print *, s%name, s%n, size(s%x), mean(s)
    print *, s%x(1:s%n)
    t = s
    t%x(1) = -99.0
    t%name = 'copy of temps'
    print *, s%x(1), t%x(1), len(t%name), ' ', t%name, ' ', s%name
    u = make('short', [1.0, 2.0])
    print *, u%name, u%n, u%x
    u = sample('ctor', [4.0, 5.0, 6.0], 3)
    print *, u%name, mean(u)
    u = sample(n=0)
    print *, allocated(u%x), allocated(u%name)
    t = u
    print *, allocated(t%x)
    allocate (m%a(2, 3))
    m%a = reshape([(real(i, 8), i = 1, 6)], [2, 3])
    m2 = m
    deallocate (m%a)
    print *, allocated(m%a), shape(m2%a), m2%a(2, 3)
    print *, total(iv)
    call resize(iv, 3)
    iv = [7, 8, 9]
    call resize(iv, 5)
    print *, iv, total(iv)
    call fresh(rv)
    call fresh(rv)
    print *, rv
    deallocate (s%x)
    print *, allocated(s%x)
end program alloc_components
