! A library written alone (--intents=every, --procedure-interfaces=functions)
! and the program using it must agree on its INTENTs:
! - apply passes n and x to REPORT, which only the program defines: written
!   alone the library cannot see that REPORT keeps them, so they are INOUT,
!   and the program's call passing a constant passes a copy;
! - save_value's name, only the FILE= of an OPEN, is INTENT(IN);
! - each passes its active DO variable to act, whose interface says IN;
! - clip, a function, changes n only sometimes: INOUT, the program's
!   reference passing a copy of a constant, assigned before the PRINT;
! - run's dummy f fits fill_all (v OUT) and fill_some (v INOUT): the
!   interface says INOUT, and fill_all takes it, so either may be passed.
subroutine apply(n, x)
    implicit none
    integer :: n
    real :: x
    call report(n, x)
end subroutine apply

subroutine save_value(fname, v)
    implicit none
    character(len=*) :: fname
    real, intent(in) :: v
    integer :: u, st
    open (newunit=u, file=fname, status='replace', iostat=st)
    if (st /= 0) then
        print '(a)', 'cannot open '//trim(fname)
        return
    end if
    write (u, *) v
    close (u, status='delete')
end subroutine save_value

subroutine each(n, act)
    implicit none
    integer, intent(in) :: n
    external act
    integer :: i
    do i = 1, n
        call act(i)
    end do
end subroutine each

integer function clip(n)
    implicit none
    integer :: n
    if (n < 0) n = 0
    clip = 2*n
end function clip

subroutine run(n, v, f)
    implicit none
    integer :: n
    real :: v(n)
    external f
    call f(n, v)
end subroutine run

subroutine fill_all(n, v)
    implicit none
    integer :: n
    real :: v(n)
    v = 1.5
end subroutine fill_all

subroutine fill_some(n, v)
    implicit none
    integer :: n
    real :: v(n)
    if (n > 1) v(1) = 2.5
end subroutine fill_some
