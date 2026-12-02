program p
    implicit none
    type :: t
        real, allocatable :: x(:)
    end type t
    type(t) :: a(3)
end program p
