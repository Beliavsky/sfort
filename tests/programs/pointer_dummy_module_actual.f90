! A module's POINTER passed to a POINTER dummy stays usable by its own name
! during the call (as through a function of the module that points to it),
! and an association the procedure gives the dummy is the actual's after.
module pointer_dummy_module_m
    implicit none
    integer, dimension(:), pointer :: p
    integer, dimension(:), pointer :: q
contains
    subroutine s(b)
        integer, pointer, dimension(:) :: b
        print *, sum(whole()), sum(all_of()), associated(p, b)
        b(1) = 10
        print *, p
        b => q
    end subroutine s
    function whole() result(kp)
        integer, pointer, dimension(:) :: kp
        kp => p
    end function whole
    function all_of() result(kp)
        integer, pointer, dimension(:) :: kp
        kp => p(:)
    end function all_of
    integer function f(b)
        integer, pointer, dimension(:) :: b
        f = size(p) + size(b)
    end function f
end module pointer_dummy_module_m

program pointer_dummy_module_actual
    use pointer_dummy_module_m
    implicit none
    allocate (p(4), source=1)
    allocate (q(2), source=7)
    print *, f(p)
    call s(p)
    print *, p, associated(p, q)
end program pointer_dummy_module_actual
