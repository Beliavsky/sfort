module geometry
    implicit none
    integer, parameter :: dp = kind(1.0d0)
contains
    ! A module procedure with internal procedures that use its arguments and locals.
    function polygon_area(x, y) result(area)
        real(dp), intent(in) :: x(:), y(:)
        real(dp) :: area
        integer :: n, i
        n = size(x)
        area = 0
        do i = 1, n
            area = area + cross(i, next(i))
        end do
        area = abs(area) / 2
    contains
        integer function next(i)
            integer, intent(in) :: i
            next = mod(i, n) + 1
        end function next
        real(dp) function cross(i, j)
            integer, intent(in) :: i, j
            cross = x(i) * y(j) - x(j) * y(i)
        end function cross
    end function polygon_area

    recursive subroutine visit(n, depth, log)
        integer, intent(in) :: n, depth
        character(len=*), intent(inout) :: log
        if (n <= 0) return
        call note()
        call visit(n - 1, depth + 1, log)
        call visit(n - 2, depth + 1, log)
    contains
        subroutine note()
            log = trim(log) // achar(iachar('0') + depth)
        end subroutine note
    end subroutine visit

    pure integer function triangle(n)
        integer, intent(in) :: n
        triangle = sum_to(n)
    contains
        pure integer function sum_to(k)
            integer, intent(in) :: k
            integer :: j
            sum_to = 0
            do j = 1, k
                sum_to = sum_to + j
            end do
        end function sum_to
    end function triangle
end module geometry

program internal_procedures
    use geometry
    implicit none
    integer :: counter, i
    real(dp) :: total
    real(dp) :: xs(4), ys(4)
    character(len=40) :: log
    integer, allocatable :: hist(:)
    counter = 0
    total = 0
    call bump()
    call bump()
    call add(2.5_dp)
    print *, counter, total
    print *, twice(counter), square(3.0_dp)
    xs = [0.0_dp, 4.0_dp, 4.0_dp, 0.0_dp]
    ys = [0.0_dp, 0.0_dp, 3.0_dp, 3.0_dp]
    print *, polygon_area(xs, ys)
    log = ''
    call visit(4, 1, log)
    print *, trim(log)
    print *, triangle(10)
    allocate (hist(3))
    hist = 0
    do i = 1, 10
        call tally(mod(i * 7, 3) + 1)
    end do
    print *, hist
    print *, fact(10), describe(counter)
    call reset_and_report()
    print *, counter
contains
    subroutine bump()
        counter = counter + 1
    end subroutine bump

    subroutine add(x)
        real(dp), intent(in) :: x
        total = total + x
        call bump()
    end subroutine add

    integer function twice(n)
        integer, intent(in) :: n
        twice = 2 * n
    end function twice

    pure real(dp) function square(x)
        real(dp), intent(in) :: x
        square = x * x
    end function square

    subroutine tally(k)
        integer, intent(in) :: k
        hist(k) = hist(k) + 1
    end subroutine tally

    recursive integer(8) function fact(n) result(f)
        integer, intent(in) :: n
        if (n <= 1) then
            f = 1
        else
            f = n * fact(n - 1)
        end if
    end function fact

    function describe(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=12) :: buf
        write (buf, '(i0)') n
        s = 'counter=' // trim(buf)
    end function describe

    subroutine reset_and_report()
        integer :: counter
        counter = -5
        print *, 'local counter', counter
    end subroutine reset_and_report
end program internal_procedures
