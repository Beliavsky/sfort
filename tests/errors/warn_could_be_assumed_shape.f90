! -Wcould-be-assumed-shape: an explicit-shape dummy of rank 1 that every
! call passes an array, used only by elements and sections with both
! bounds (x, w), which could be assumed shape; not one a call passes an
! array element (c), one used whole (y), nor one passed on (z).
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

program warn_assumed_shape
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
end program warn_assumed_shape
! SFORT-OPTIONS: -Wcould-be-assumed-shape
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_could_be_assumed_shape.f90:8:25: warning: dummy argument "x" could be assumed shape: every call passes an array, and only its elements and bounded sections are used [-Wcould-be-assumed-shape]
! (Then:)
! warn_could_be_assumed_shape.f90:20:28: warning: dummy argument "w" could be assumed shape: every call passes an array, and only its elements and bounded sections are used [-Wcould-be-assumed-shape]
