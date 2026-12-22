! A structure assigned to a whole array of structures, as a variable or a
! constructor, in an assignment or an initialization (a PARAMETER too):
! its array components become those of every element.
program struct_broadcast_array_component
    implicit none
    type ty
        real :: a
        integer :: c(2)
        character(len=3) :: s(2)
    end type ty
    type(ty), parameter :: o(2) = ty(1.0, [3, 5], ['ab ', 'cd '])
    type(ty) :: v(3) = ty(2.0, [1, 2], ['x  ', 'y  '])
    type(ty) :: g(2, 2), s
    print *, o(2)%c, o(1)%a, o(2)%s, v(3)%c, v(2)%a
    s = ty(4.0, [7, 8], ['p  ', 'q  '])
    v = s
    print *, v(1)%c, v(3)%s, v(2)%a
    g = ty(5.0, [9, 10], ['r  ', 's  '])
    print *, g(2, 1)%c, g(1, 2)%s, g(2, 2)%a
    g(:, 2) = s
    print *, g(1, 2)%c, g(2, 1)%c
end program struct_broadcast_array_component
