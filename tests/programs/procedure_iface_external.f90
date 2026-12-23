! PROCEDURE(iface) :: f, not a dummy and without POINTER: an external
! procedure with that interface (Fujitsu suite 0071_0000).
module procedure_iface_external_m
    implicit none
    abstract interface
        integer function op(i)
            integer, intent(in) :: i
        end function op
        subroutine act(i)
            integer, intent(in) :: i
        end subroutine act
    end interface
contains
    integer function apply(i)
        integer, intent(in) :: i
        procedure(op) :: twice
        procedure(act) :: report
        apply = twice(i)
        call report(apply)
    end function apply
end module procedure_iface_external_m

program procedure_iface_external
    use procedure_iface_external_m
    implicit none
    print *, apply(21)
end program procedure_iface_external

integer function twice(i)
    implicit none
    integer, intent(in) :: i
    twice = 2*i
end function twice

subroutine report(i)
    implicit none
    integer, intent(in) :: i
    print *, 'got', i
end subroutine report
