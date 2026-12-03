module m
    implicit none
    type :: pt
        integer :: x = 0
        real :: y = 0
    end type pt
contains
    subroutine bump(n, r, s, l)
        integer, value :: n
        real(8), value :: r
        character(len=5), value :: s
        logical, value :: l
        n = n + 1
        r = r * 2
        s(1:1) = 'X'
        l = .not. l
        print *, n, r, s, l
    end subroutine bump
    integer function countdown(n) result(k)
        integer, value :: n
        k = 0
        do while (n > 0)
            n = n - 2
            k = k + 1
        end do
    end function countdown
    pure integer function gcd(a, b)
        integer, value :: a, b
        integer :: t
        do while (b /= 0)
            t = mod(a, b)
            a = b
            b = t
        end do
        gcd = a
    end function gcd
    elemental real function halve(x)
        real, value :: x
        x = x / 2
        halve = x
    end function halve
    subroutine stmt_form(i, z)
        integer :: i
        complex :: z
        value :: i, z
        i = i * 10
        z = z * (0, 1)
        print *, i, z
    end subroutine stmt_form
    subroutine opt(n)
        integer, value, optional :: n
        if (present(n)) then
            n = n + 100
            print *, 'present', n
        else
            print *, 'absent'
        end if
    end subroutine opt
    subroutine move(p)
        type(pt), value :: p
        p%x = p%x + 5
        p%y = -1
        print *, p%x, p%y
    end subroutine move
    recursive integer function fact(n) result(f)
        integer, value :: n
        f = 1
        if (n > 1) then
            n = n - 1
            f = (n + 1) * fact(n)
        end if
    end function fact
end module m

program v1
    use m
    implicit none
    integer :: k = 3, i = 7
    real(8) :: r = 1.5d0
    character(len=5) :: s = 'hello'
    logical :: l = .true.
    complex :: z = (1, 2)
    type(pt) :: p
    call bump(k, r, s, l)
    print *, k, r, s, l
    call bump(k + 1, 2d0, 'abcde', .false.)
    print *, countdown(k), k, gcd(i * 6, 84), i
    print *, halve([1.0, 3.0]), halve(5.0)
    call stmt_form(i, z)
    print *, i, z
    call opt(k)
    call opt()
    print *, k
    p = pt(1, 2.5)
    call move(p)
    print *, p%x, p%y
    print *, fact(5), fact(k)
end program v1
