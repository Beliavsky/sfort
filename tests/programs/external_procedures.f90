! External procedures before and after the main program, called with
! and without interface blocks, in the style of older code.
subroutine swap(a, b)
    real :: a, b
    real :: t
    t = a
    a = b
    b = t
end subroutine swap

real function hypot2(x, y)
    real :: x, y
    hypot2 = sqrt(x * x + y * y)
end function hypot2

module linalg
    implicit none
contains
    real function norm1(v)
        real, intent(in) :: v(:)
        integer :: i
        real :: s
        real, external :: hypot2
        s = 0
        do i = 1, size(v)
            s = s + hypot2(v(i), 0.0)
        end do
        norm1 = s
    end function norm1
end module linalg

program legacy
    use linalg
    implicit none
    interface
        subroutine fill(v, n, val)
            integer, intent(in) :: n
            real, intent(out) :: v(:)
            real, intent(in) :: val
        end subroutine fill
        integer function triple(k)
            integer, intent(in) :: k
        end function triple
        subroutine accumulate(v, total)
            real :: v(:)
            integer :: total
        end subroutine accumulate
    end interface
    integer :: counter
    real :: hypot2
    external :: swap
    real :: p, q, w(4)
    integer :: n
    p = 1.0
    q = 2.0
    call swap(p, q)
    print *, p, q
    print *, hypot2(3.0, 4.0), hypot2(p, q)
    call fill(w, 4, 2.5)
    print *, w, norm1(w)
    n = 7
    print *, triple(n), triple(3), counter(), counter()
    call accumulate(w, n)
    print *, n
    call swap(w(1), w(4))
    print *, w
end program legacy

subroutine fill(v, n, val)
    integer, intent(in) :: n
    real, intent(out) :: v(:)
    real, intent(in) :: val
    integer :: i
    do i = 1, n
        v(i) = val * i
    end do
end subroutine fill

integer function triple(k)
    integer :: k
    triple = 3 * k
end function triple

integer function counter()
    integer, save :: calls = 0
    calls = calls + 1
    counter = calls
end function counter

subroutine accumulate(v, total)
    real :: v(:)
    integer :: total
    total = total + int(sum(v))
end subroutine accumulate
