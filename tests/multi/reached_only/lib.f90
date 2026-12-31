! direct: called by the main program.
subroutine direct(i)
    integer, intent(in) :: i
    print *, 'direct', i
    call chained()
end subroutine direct

! chained: only direct calls it.
subroutine chained()
    print *, 'chained'
end subroutine chained

! UNUSED1: nothing calls it.
! (A second comment line.)
subroutine unused1()
    call only_from_unused()
end subroutine unused1

integer function as_function(i)
    integer, intent(in) :: i
    as_function = 10*i
end function as_function

subroutine only_from_unused()
    print *, 'never'
end subroutine only_from_unused

subroutine takes(f)
    external f
    call f()
end subroutine takes

subroutine passed()
    print *, 'passed'
end subroutine passed

subroutine by_iface(i)
    integer, intent(in) :: i
    print *, 'by_iface', i
end subroutine by_iface

subroutine called_by_module()
    print *, 'called_by_module'
end subroutine called_by_module

real function unused2(x)
    real, intent(in) :: x
    unused2 = x
end function unused2

subroutine from_internal()
    print *, 'from_internal'
end subroutine from_internal

block data init
    integer :: k
    common /blk/ k
    data k /42/
end block data init
