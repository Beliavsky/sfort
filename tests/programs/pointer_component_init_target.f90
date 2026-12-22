! A POINTER component initialized with a target, => t (F2008): every object
! of the type starts associated with t, also where t is PRIVATE to the
! type's module, in a module variable, the main program and a procedure.
! gfortran 16 and 17 crash on the array component (docs/compiler-bugs.md);
! the expected output, checked with ifx, is in pointer_component_init_target.out.
! BACKEND-SKIP: gfortran crashes on an array pointer component initialized with a target
module pointer_component_init_target_m
    implicit none
    integer, target, private :: count = 2
    real, target, private :: table(4) = [1.0, 2.0, 3.0, 4.0]
    type counter
        integer, pointer :: p => count
        real, pointer :: row(:) => table
        integer, pointer :: none => null()
    end type counter
    type(counter) :: shared
contains
    subroutine bump()
        type(counter) :: local
        local%p = local%p + 1
        print *, local%p, associated(local%none), sum(local%row)
    end subroutine bump
end module pointer_component_init_target_m

program pointer_component_init_target
    use pointer_component_init_target_m
    implicit none
    type(counter) :: c
    print *, c%p, shared%p, size(c%row), c%row(3)
    call bump()
    call bump()
    print *, c%p, shared%p
    shared%row(1) = 10.0
    print *, c%row
end program pointer_component_init_target
