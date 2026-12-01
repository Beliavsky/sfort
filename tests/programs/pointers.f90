program pointers
    implicit none
    real, target :: a(6), m(3, 4)
    real, pointer :: p(:) => null(), q(:), col(:), w(:, :)
    real, pointer :: s => null(), t
    real, target :: x = 1.5, y
    integer, pointer :: ip(:)
    integer :: i, n
    character(len=5), target :: word = 'hello'
    character(len=5), pointer :: wp
    a = [(real(i), i = 1, 6)]
    m = reshape([(real(i), i = 1, 12)], [3, 4])
    print *, associated(p), associated(s)
    p => a
    print *, associated(p), associated(p, a), size(p), p(3)
    p(3) = 30
    print *, a
    q => p
    q(1) = -1
    print *, a(1), associated(q, a), associated(q, p)
    p => a(2:5)
    print *, size(p), lbound(p), p
    p = 0
    print *, a
    col => m(:, 2)
    print *, col, sum(col)
    w => m
    w(3, 4) = 99
    print *, m(3, 4), shape(w)
    s => x
    print *, s, associated(s, x), associated(s, y)
    s = s * 4
    print *, x
    t => a(6)
    t = t + 100
    print *, a(6), t
    allocate (ip(5))
    ip = [(i * i, i = 1, 5)]
    print *, ip, size(ip)
    deallocate (ip)
    print *, associated(ip)
    allocate (s)
    s = 7.25
    print *, s, x
    deallocate (s)
    nullify (p, q)
    print *, associated(p), associated(q)
    wp => word
    wp(1:1) = 'J'
    print *, word
    n = count_positive(a)
    print *, n
    p => a
    call scale(p, 2.0)
    print *, a
contains
    integer function count_positive(v)
        real, intent(in) :: v(:)
        count_positive = count(v > 0)
    end function count_positive
    subroutine scale(v, f)
        real, intent(inout) :: v(:)
        real, intent(in) :: f
        v = v * f
    end subroutine scale
end program pointers
