module m
    implicit none
    type :: date
        integer :: y = 0
    end type date
    interface operator(-)
        module procedure minus
    end interface
contains
    elemental integer function minus(a, b)
        type(date), intent(in) :: a, b
        minus = a%y - b%y
    end function minus
end module m

program t30
    use m
    implicit none
    type(date) :: mat(2, 3), d(2)
    integer :: i, j
    do i = 1, 2
        do j = 1, 3
            mat(i, j)%y = 10 * i + j
        end do
    end do
    d(1)%y = 5
    d(2)%y = 1
    do i = 1, 2
        print *, max(0, (mat(i, :) - d(i)) / 2), mat(:, 3) - d
    end do
end program t30
