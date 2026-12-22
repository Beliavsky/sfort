! Pointers to components of a TARGET structure, and a pointer initialized
! with one.
module pointer_to_target_component_m
    implicit none
    type pair
        integer :: n = 119
        integer :: a(4) = [1, 2, 3, 4]
    end type pair
    type(pair), target :: obj
    integer, pointer :: first => obj%n
end module pointer_to_target_component_m

program pointer_to_target_component
    use pointer_to_target_component_m
    implicit none
    integer, pointer :: q, r(:)
    q => obj%n
    r => obj%a(2:3)
    q = 5
    r = 0
    print *, obj%n, obj%a, first, associated(q, obj%n), associated(first, obj%n)
end program pointer_to_target_component
