! A variable passed twice to a subroutine is allowed when the subroutine
! changes neither dummy: here ierm passes indic on to ermsg, which only
! prints it (MATH77's DFMIN calls IERM1('DFMIN', MODE, ..., MODE, ...)).
! Whether a dummy changes is followed into external subroutines the
! program has, and into its functions (MATH77's DG7LIT(..., P, P, ...)
! passes P to DV2NRM, which only reads it).
program alias_through_call
    implicit none
    integer :: mode
    real :: v(3) = [3.0, 4.0, 12.0]
    mode = 3
    call ierm('dfmin', mode, 'mode', mode)
    print *, mode
    call scaled(mode, mode, v)
    print *, v
end program alias_through_call

subroutine ierm(subnam, indic, label, value)
    character(len=*) :: subnam, label
    integer :: indic, value
    call ermsg(subnam, indic)
    call ierv(label, value)
end subroutine ierm

subroutine ermsg(subnam, indic)
    character(len=*) :: subnam
    integer :: indic
    print *, subnam, ' error ', indic
end subroutine ermsg

subroutine ierv(label, value)
    character(len=*) :: label
    integer :: value
    print *, label, ' = ', value
end subroutine ierv

subroutine scaled(p, ps, x)
    integer :: p, ps
    real :: x(p), nrm2
    x(1:ps) = x(1:ps) / nrm2(p, x)
end subroutine scaled

real function nrm2(n, x)
    integer :: n
    real :: x(n)
    nrm2 = sqrt(sum(x**2))
end function nrm2
