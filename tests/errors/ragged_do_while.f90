program p
    implicit none
    type :: v
        integer, allocatable :: x(:)
    end type v
    type(v) :: a(3)
    integer :: i
    i = 1
    do while (a(i)%x(1) > 0)
        i = i + 1
    end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ragged_do_while.f90:9:5: error: a DO WHILE condition that uses an ALLOCATABLE component of an element of an array of structures is not supported yet; assign it to a variable first
