program p
    implicit none
    type :: t
        integer :: a
        real :: b(2)
    end type t
    type(t) :: x(2, 2)
    integer :: i, j
    do j = 1, 2
        do i = 1, 2
            x(i, j) = t(10 * i + j, [real(i), real(j)])
        end do
    end do
    print *, x
    write (*, "(i4, 2f5.1)") x
    open (10, status="scratch")
    write (10, *) x
    rewind (10)
    do j = 1, 2
        do i = 1, 2
            x(i, j) = t(0, [0.0, 0.0])
        end do
    end do
    read (10, *) x
    print *, x(2, 1), x(1, 2)
end program p
