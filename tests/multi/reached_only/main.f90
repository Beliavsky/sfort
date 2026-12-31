! --reached-only: the external procedures of lib.f90 that nothing reached
! names are not compiled; those called, referenced as functions, passed as
! arguments, named in a module's interface body, called from a module or
! internal procedure, and BLOCK DATA, are, and the program runs as
! compiled whole.
module prune_m
    implicit none
    interface
        subroutine by_iface(i)
            integer, intent(in) :: i
        end subroutine by_iface
    end interface
contains
    subroutine from_module()
        call called_by_module()
    end subroutine from_module
end module prune_m

program prune
    use prune_m
    implicit none
    external passed
    integer, external :: as_function
    integer :: k
    common /blk/ k
    call direct(2)
    print *, as_function(3)
    call takes(passed)
    call by_iface(4)
    call from_module()
    call inner()
    print *, k
contains
    subroutine inner()
        call from_internal()
    end subroutine inner
end program prune
