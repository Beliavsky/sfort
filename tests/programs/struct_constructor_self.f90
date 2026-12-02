! An array constructor that uses its own target, as in x = [x, d].
program t4
    implicit none
    type :: date
        integer :: month = 0, day = 0
    end type date
    type(date), allocatable :: x(:)
    type(date) :: d
    d = date(1, 2)
    allocate (x(1))
    x = [x, d]
    print *, size(x), x
end program t4
