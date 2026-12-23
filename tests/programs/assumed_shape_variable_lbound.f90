! Assumed-shape dummy arrays whose lower bounds are not constant, a(k:, k+1:):
! set on entry from the other arguments (Fujitsu suite 0072_0015).
module assumed_shape_variable_lbound_m
    implicit none
contains
    subroutine ss(k, a, b)
        integer, intent(in) :: k
        real, intent(in) :: a(k:, k + 1:)
        real, intent(in), optional :: b(2*k:)
        print *, lbound(a), ubound(a), a(k, k + 1), a(k + 1, k + 3)
        if (present(b)) print *, lbound(b), ubound(b), b(2*k)
    end subroutine ss
end module assumed_shape_variable_lbound_m

program assumed_shape_variable_lbound
    use assumed_shape_variable_lbound_m
    implicit none
    real :: x(2, 3)
    integer :: i
    x = reshape([(real(i), i=1, 6)], [2, 3])
    call ss(3, x)
    call ss(-1, x, [5.0, 6.0])
    call ss(0, x(2:1:-1, :))
end program assumed_shape_variable_lbound
