! EXPECT-EXIT: 2
! EXPECT-STDERR: vector_undefined_element.f90:11:11: error: array element "x(777)" is used before it is defined
! A large array with one element never set: the element loop still finds it.
program vector_undefined_element
    implicit none
    real(8) :: x(1000), y(1000)
    integer :: i
    do i = 1, 1000
        if (i /= 777) x(i) = i
    end do
    y = 2*x + 1
    print *, sum(y)
end program vector_undefined_element
