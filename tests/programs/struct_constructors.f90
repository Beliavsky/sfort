module shapes
    implicit none
    type :: vec2
        real :: x = 0, y = 0
    end type vec2
    type :: item
        character(len=6) :: name = ''
        integer :: qty(2) = 0
    end type item
end module shapes

program struct_constructors
    use shapes
    implicit none
    type(vec2) :: w(3), u
    type(vec2), allocatable :: path(:)
    type(item) :: stock(2)
    type(item), allocatable :: more(:)
    integer :: i
    w = [vec2(1.0, 0.0), vec2(0.0, 2.0), vec2(1.0, 1.0)]
    print *, w
    u = vec2(9.0, 9.0)
    path = [vec2(0.0, 0.0), (vec2(real(i), real(i * i)), i = 1, 4), u]
    print *, size(path), lbound(path), ubound(path)
    print '(2f6.1)', path
    path = [vec2(-1.0, -1.0)]
    print *, size(path), path(1)
    stock = [item('bolts', [10, 20]), item('nuts', [5, 0])]
    print *, stock(2)%name, stock(1)%qty
    more = [(item('x', [i, -i]), i = 1, 3), stock]
    print *, size(more)
end program struct_constructors
