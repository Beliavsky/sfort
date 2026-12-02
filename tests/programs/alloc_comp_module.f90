! Module variables with ALLOCATABLE array components, used from the program.
module store
    implicit none
    type :: rec
        real, allocatable :: x(:)
        integer :: id = 0
    end type rec
    type :: shelf
        type(rec), allocatable :: items(:)
    end type shelf
    type(shelf) :: global
    type(rec) :: table(3)
end module store

program t5
    use store
    implicit none
    integer :: i, k
    allocate (global%items(2))
    global%items(2)%x = [1.0, 2.0, 3.0]
    global%items(2)%id = 7
    do i = 1, 3
        table(i)%x = [(real(i * k), k = 1, i)]
        table(i)%id = i
    end do
    print *, allocated(global%items(1)%x), size(global%items(2)%x), global%items(2)%x, global%items%id
    do i = 1, 3
        print *, table(i)%id, table(i)%x
    end do
    table(1) = table(3)
    table(3)%x(1) = -1
    print *, table(1)%x, table(3)%x
end program t5
