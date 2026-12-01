module m
    implicit none
    integer :: calls = 0
contains
    impure elemental subroutine report(x, tag)
        real, intent(in) :: x
        character(*), intent(in) :: tag
        calls = calls + 1
        print *, tag, x
    end subroutine report
    impure elemental subroutine bump(n)
        integer, intent(inout) :: n
        calls = calls + 1
        n = n + calls
    end subroutine bump
    impure elemental real function noisy(x)
        real, intent(in) :: x
        calls = calls + 1
        print *, 'noisy', x
        noisy = 2 * x
    end function noisy
end module m
program p
    use m
    implicit none
    real :: a(3) = [1.0, 2.0, 3.0], b(3)
    integer :: k(4) = 0
    call report(a, 'a =')
    call report(5.0, 'scalar')
    call bump(k)
    print *, k, calls
    b = noisy(a) + 1
    print *, b, calls
end program p
