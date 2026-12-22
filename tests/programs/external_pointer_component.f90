! An external procedure whose dummy is of a derived type with POINTER and
! ALLOCATABLE components needs no explicit interface (only an argument
! that is itself a POINTER or ALLOCATABLE does).
module external_pointer_component_m
    implicit none
    type tt
        integer, pointer :: p(:) => null()
        real, allocatable :: r(:)
    end type tt
    integer, pointer :: t(:)
end module external_pointer_component_m

subroutine fill(x)
    use external_pointer_component_m
    implicit none
    type(tt) :: x
    allocate (t(4))
    t = [1, 2, 3, 4]
    x%p => t(2:3)
    x%r = [0.5, 1.5]
end subroutine fill

program external_pointer_component
    use external_pointer_component_m
    implicit none
    type(tt) :: a
    call fill(a)
    print *, associated(a%p, t(2:3)), a%p, a%r
end program external_pointer_component
