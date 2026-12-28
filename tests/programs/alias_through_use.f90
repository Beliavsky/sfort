! The same variable passed twice to a procedure whose dummies the callees
! only read (SLATEC's CALL DBSPVD(T, K, IT, X(1), K, ...)): the check that
! the call does not alias a dummy that changes follows a call to a module
! procedure made accessible by USE, not the external procedure of the same
! name that it hides (here a wrapper of that name, as fortran-bug-checks'
! shim has).
module alias_through_use_m
    implicit none
contains
    subroutine spline(k, ileft, v)
        integer, intent(in) :: k, ileft
        real, intent(out) :: v
        v = real(10*k + ileft)
    end subroutine spline
end module alias_through_use_m

subroutine impl_spline(k, ileft, v)
    use alias_through_use_m, only: spline
    implicit none
    integer :: k, ileft
    real :: v
    call spline(k, ileft, v)
end subroutine impl_spline

subroutine spline(k, ileft, v)
    implicit none
    integer :: k, ileft
    real :: v
    call impl_spline(k, ileft, v)
end subroutine spline

subroutine outer(k, ileft, v)
    implicit none
    integer :: k, ileft
    real :: v
    call spline(k, ileft, v)
end subroutine outer

program alias_through_use
    implicit none
    integer :: k
    real :: v
    k = 4
    call outer(k, k, v)
    print *, v
end program alias_through_use
