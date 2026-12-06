module m
    implicit none
    type :: a1
        character(len=3) :: c
        integer :: i
        real(8) :: r
    end type a1
    type :: a2
        logical :: l
        type(a1) :: inner(2)
        complex :: z
        character(len=5) :: s
    end type a2
    type, extends(a1) :: a3
        integer(8) :: k
        real :: x(3)
    end type a3
contains
    subroutine show_len(c)
        character(len=*), intent(in) :: c
        print *, storage_size(c)
    end subroutine show_len
end module m

program n1
    use m
    implicit none
    real :: x(7), y(3, 4), w(2, 3, 2)
    real(8) :: d(5), big(3), tiny8(2)
    integer :: i, j
    type(a1) :: t1(4)
    type(a2) :: t2
    type(a3) :: t3
    character(len=7) :: cs(2)
    character(len=:), allocatable :: dc
    x = [3.0, -4.0, 0.0, 1.5e-3, 2.25, -7.125, 0.1]
    d = [1d0, 2d0, 3d0, 4d0, 5.5d0]
    big = [1d200, 3d200, -2d200]
    tiny8 = [1d-200, 3d-201]
    do i = 1, 3
        do j = 1, 4
            y(i, j) = sin(real(i * 7 + j)) * 10.0 ** (j - 2)
        end do
    end do
    w = reshape([(real(i) / 3, i = 1, 12)], shape(w))
    print *, norm2(x), norm2(x(2:6:2)), norm2(d), norm2(big), norm2(tiny8)
    print *, norm2(y), norm2(y, dim=1)
    print *, norm2(y, 2)
    print *, norm2(w, dim=3)
    print *, norm2([0.0, 0.0]), norm2(d(1:0))
    print *, storage_size(1), storage_size(1_8), storage_size(1.0), storage_size(1d0), storage_size(.true.)
    print *, storage_size((1.0, 2.0)), storage_size((1d0, 2d0)), storage_size('abcde'), storage_size(x)
    print *, storage_size(t1), storage_size(t2), storage_size(t3)
    print *, storage_size(cs), storage_size(t2%s), storage_size(1, kind=8)
    dc = 'hello world'
    print *, storage_size(dc)
    call show_len('xyz')
end program n1
