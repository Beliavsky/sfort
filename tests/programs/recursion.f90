module recursion
    implicit none
contains
    recursive integer(8) function factorial(n) result(f)
        integer, intent(in) :: n
        if (n <= 1) then
            f = 1
        else
            f = n * factorial(n - 1)
        end if
    end function factorial

    recursive function fib(n) result(r)
        integer, intent(in) :: n
        integer :: r
        if (n < 2) then
            r = n
        else
            r = fib(n - 1) + fib(n - 2)
        end if
    end function fib

    recursive logical function is_even(n) result(e)
        integer, intent(in) :: n
        if (n == 0) then
            e = .true.
        else
            e = is_odd(n - 1)
        end if
    end function is_even

    recursive logical function is_odd(n) result(o)
        integer, intent(in) :: n
        if (n == 0) then
            o = .false.
        else
            o = is_even(n - 1)
        end if
    end function is_odd

    recursive subroutine quicksort(a)
        real(8), intent(inout) :: a(:)
        real(8) :: pivot, t
        integer :: i, j, n
        n = size(a)
        if (n < 2) return
        pivot = a(n / 2 + 1)
        i = 1
        j = n
        do
            do while (a(i) < pivot)
                i = i + 1
            end do
            do while (a(j) > pivot)
                j = j - 1
            end do
            if (i >= j) exit
            t = a(i)
            a(i) = a(j)
            a(j) = t
            i = i + 1
            j = j - 1
        end do
        call quicksort(a(1:i - 1))
        call quicksort(a(i:n))
    end subroutine quicksort

    recursive function reverse(s) result(r)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: r
        if (len(s) <= 1) then
            r = s
        else
            r = reverse(s(2:)) // s(1:1)
        end if
    end function reverse

    recursive function binary(n) result(digits)
        integer, intent(in) :: n
        integer, allocatable :: digits(:)
        if (n < 2) then
            digits = [n]
        else
            digits = [binary(n / 2), mod(n, 2)]
        end if
    end function binary

    recursive integer function ackermann(m, n) result(a)
        integer, intent(in) :: m, n
        if (m == 0) then
            a = n + 1
        else if (n == 0) then
            a = ackermann(m - 1, 1)
        else
            a = ackermann(m - 1, ackermann(m, n - 1))
        end if
    end function ackermann

    recursive subroutine hanoi(n, from, to, via, moves)
        integer, intent(in) :: n, from, to, via
        integer, intent(inout) :: moves
        if (n == 0) return
        call hanoi(n - 1, from, via, to, moves)
        moves = moves + 1
        call hanoi(n - 1, via, to, from, moves)
    end subroutine hanoi
end module recursion

program use_recursion
    use recursion
    implicit none
    real(8) :: x(10)
    integer :: moves, i
    print *, factorial(20), (fib(i), i = 0, 15)
    print *, is_even(10), is_odd(7), is_even(7)
    x = [5d0, 3d0, 9d0, 1d0, 7d0, 2d0, 8d0, 6d0, 4d0, 0d0]
    call quicksort(x)
    print *, x
    print *, reverse('recursion'), ' ', reverse('a'), '|', reverse(''), '|'
    print *, binary(37), size(binary(1024))
    print *, ackermann(2, 3), ackermann(3, 3)
    moves = 0
    call hanoi(10, 1, 3, 2, moves)
    print *, moves
end program use_recursion
