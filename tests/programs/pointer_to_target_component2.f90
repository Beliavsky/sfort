! A pointer to a component of a structure given TARGET by a separate
! statement, in a module and as a component's initial target.
module pointer_to_target_component2_m
    implicit none
    type pair
        integer :: n
    end type pair
    target :: obj
    type(pair) :: obj = pair(2)
    type holder
        integer, pointer :: p => obj%n
    end type holder
end module pointer_to_target_component2_m

program pointer_to_target_component2
    use pointer_to_target_component2_m
    implicit none
    integer, pointer :: q
    type(holder) :: h
    q => obj%n
    q = q + 1
    print *, obj%n, h%p
end program pointer_to_target_component2
