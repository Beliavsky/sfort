! SFORT-OPTIONS: --assumed-shape
! With --assumed-shape an explicit-shape dummy of rank 1 is declared
! assumed shape where every call passes an array of rank 1 and the
! procedure uses only its elements and sections with both bounds: x(:)
! for x(n), w(0:) for w(0:n), also for a caller's section. Not one a call
! passes an array element (sequence association: the elements from it
! on), one used whole (its size would change), nor one passed on to
! another procedure.
subroutine total(n, x, s)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: x(n)
    real, intent(out) :: s
    integer :: i
    s = 0.0
    do i = 1, n
        s = s + x(i)
    end do
end subroutine total

subroutine weights(n, w)
    implicit none
    integer, intent(in) :: n
    real, intent(inout) :: w(0:n)
    w(0:n) = 2.0*w(0:n)
end subroutine weights

subroutine column(n, c, s)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: c(n)
    real, intent(out) :: s
    s = c(1) + c(n)
end subroutine column

subroutine whole(n, y)
    implicit none
    integer, intent(in) :: n
    real, intent(inout) :: y(n)
    y = y + 1.0
end subroutine whole

subroutine pass_on(n, z, s)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: z(n)
    real, intent(out) :: s
    call total(n, z, s)
end subroutine pass_on

program assumed_shape_test
    implicit none
    real :: a(5), b(0:3), m(3, 2), s, t
    a = [1.0, 2.0, 3.0, 4.0, 5.0]
    b = [1.0, 1.5, 2.0, 2.5]
    m = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [3, 2])
    call total(5, a, s)
    call total(3, a(2:4), t)
    print *, s, t
    call weights(3, b)
    print *, b
    call column(3, m(1, 2), s)
    print *, s
    call whole(4, a)
    print *, a
    call pass_on(2, a, s)
    print *, s
end program assumed_shape_test
! EMIT-CONTAINS: real, intent(in) :: x(:)
! EMIT-CONTAINS: real, intent(inout) :: w(0:)
! EMIT-CONTAINS: real, intent(in) :: c(n)
! EMIT-CONTAINS: real, intent(inout) :: y(n)
! EMIT-CONTAINS: real, intent(in) :: z(n)
