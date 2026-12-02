! FORALL statements and constructs: masks, strides, several indices, array
! sections as targets, nested FORALL, assignments whose right side uses the
! target (all values are computed before any is assigned), and index names
! that are local to the FORALL.
program forall_test
    implicit none
    integer, parameter :: n = 6
    integer :: i, j, a(n), b(n), m(3, 4), ivec(5)
    real(8) :: x(n), y(3, 2), z(3, 2), w(n)
    logical :: tf(n)
    character(len=4) :: s(3), t(2)
    character(len=9) :: st(6)
    i = 99
    forall (i = 1:n) a(i) = i * i
    print *, a, 'i =', i
    forall (j = 1:n, mod(a(j), 2) == 0) b(j) = -a(j)
    forall (j = 1:n, mod(a(j), 2) /= 0) b(j) = a(j)
    print *, b
    forall (i = 1:3, j = 1:4) m(i, j) = 10 * i + j
    print *, m
    forall (i = 1:n:2) a(i) = 0
    print *, a
    forall (i = n:1:-1) b(i) = i
    print *, b
    ! The right side uses the target: the old values are used.
    a = [(i, i = 1, n)]
    forall (i = 2:n) a(i) = a(i - 1) * 10
    print *, a
    a = [(i, i = 1, n)]
    forall (i = 1:n) a(i) = a(n + 1 - i)
    print *, a
    a = [(i, i = 1, n)]
    forall (i = 1:n - 1, a(i + 1) > 3) a(i + 1) = a(i) + 100
    print *, a
    ! Sections as targets, as in matrix code.
    y = reshape([1d0, 2d0, 3d0, 4d0, 5d0, 6d0], [3, 2])
    x(1:2) = [2d0, 4d0]
    forall (i = 1:2) z(:, i) = y(:, i) / x(i)
    print *, z
    w = [-1d0, 2d0, 3d0, -4d0, -5d0, 6d0]
    tf(1) = .false.
    forall (i = 2:n) tf(i) = (w(i) > 0 .and. w(i - 1) < 0) .or. (w(i) < 0 .and. w(i - 1) > 0)
    print *, tf
    s = ['ab  ', 'cd  ', 'ef  ']
    t = ['x   ', 'yz  ']
    forall (i = 1:3, j = 1:2) st(i + (j - 1) * 3) = trim(s(i)) // '-' // trim(t(j))
    print *, st
    forall (j = 1:5) ivec(j) = count(a > j)
    print *, ivec
    ! The construct: each statement for all index values in turn.
    forall (i = 1:n)
        a(i) = i
        b(i) = a(n + 1 - i) + 100
    end forall
    print *, a, b
    named: forall (i = 1:3)
        forall (j = 1:4, j >= i)
            m(i, j) = -(10 * i + j)
        end forall
    end forall named
    print *, m
end program forall_test
