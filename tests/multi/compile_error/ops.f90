module ops
    implicit none
contains
    integer function add(a, b)
        integer, intent(in) :: a, b
        add = a + b
    end function add
end module ops
