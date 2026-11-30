module sorting
    implicit none
contains
    pure subroutine swap(a, b)
        integer, intent(inout) :: a, b
        integer :: t
        t = a
        a = b
        b = t
    end subroutine swap

    pure subroutine sort(x)
        integer, intent(in out) :: x(:)
        integer :: i, j
        do i = 2, size(x)
            j = i
            do while (j > 1)
                if (x(j - 1) <= x(j)) exit
                call swap(x(j - 1), x(j))
                j = j - 1
            end do
        end do
    end subroutine sort

    pure subroutine stats(x, mean, sd, n)
        real(8), intent(in) :: x(:)
        real(8), intent(out) :: mean, sd
        integer, intent(out) :: n
        n = size(x)
        mean = sum(x) / n
        sd = sqrt(sum((x - mean)**2) / (n - 1))
    end subroutine stats

    pure subroutine fill(v, value)
        real(8), intent(out) :: v(:)
        real(8), intent(in) :: value
        v = value
    end subroutine fill

    pure subroutine scale_rows(a, f)
        real(8), intent(inout) :: a(:, :)
        real(8), intent(in) :: f(:)
        integer :: i
        do i = 1, size(a, 1)
            a(i, :) = a(i, :) * f(i)
        end do
    end subroutine scale_rows
end module sorting

module report
    use sorting, only: stats
    implicit none
contains
    subroutine show(label, x)
        real(8), intent(in) :: x(:)
        integer, intent(in) :: label
        real(8) :: m, s
        integer :: n
        call stats(x, m, s, n)
        print '(a, i0, a, i0, 2(a, f8.4))', 'set ', label, ': n = ', n, ', mean = ', m, ', sd = ', s
    end subroutine show

    subroutine banner
        print '(a)', '--- report ---'
    end subroutine banner

    subroutine check(ok)
        logical, intent(in) :: ok
        if (.not. ok) then
            print *, 'check failed'
            stop 3
        end if
        print *, 'check passed'
        return
    end subroutine check

    subroutine roll(x)
        real(8), intent(out) :: x(:)
        call random_number(x)
    end subroutine roll
end module report

program use_subroutines
    use sorting
    use report
    implicit none
    integer :: v(8), a, b, k
    real(8) :: x(5), m, s, y(6), g(2, 3), r(100)
    integer :: n
    a = 1
    b = 2
    call swap(a, b)
    print *, a, b
    v = [5, 3, 8, 1, 9, 2, 7, 4]
    call sort(v)
    print *, v
    v = [5, 3, 8, 1, 9, 2, 7, 4]
    call sort(v(2:7))
    print *, v
    call sort(v(8:1:-1))
    print *, v
    call swap(v(1), v(8))
    print *, v
    x = [2d0, 4d0, 4d0, 5d0, 7d0]
    call stats(x, m, s, n)
    print *, n, m, s
    call stats(sd=s, x=x(1:3), n=n, mean=m)
    print *, n, m, s
    call fill(y, 2.5d0)
    print *, y
    call fill(y(2:6:2), -1d0)
    print *, y
    g = reshape([1d0, 2d0, 3d0, 4d0, 5d0, 6d0], [2, 3])
    call scale_rows(g, [10d0, 100d0])
    print *, g
    call banner
    call show(1, x)
    call show(2, y)
    call check(all(v > 0))
    call roll(r)
    print *, all(r >= 0 .and. r < 1)
    do k = 1, 3
        call swap(v(k), v(9 - k))
    end do
    print *, v
end program use_subroutines
