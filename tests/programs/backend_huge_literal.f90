! The backend writes a REAL literal that is exactly the largest value, the
! smallest normal value or the epsilon of its kind as huge, tiny or
! epsilon of one of that kind, 1.79769313486231571d308 as huge(1.0_rk)
! where rk names double precision and 3.4028235e38 as huge(1.0), so that
! the code still builds and means the same when the kind is changed (as 52
! of Burkardt's tests needed in single precision). Other values stay.
module huge_lit
    implicit none
    integer, parameter :: rk = kind(1.0d+00)
contains
    function r8_huge() result(value)
        real(rk) :: value
        value = 1.79769313486231571d+308
    end function r8_huge
    function r8_eps() result(value)
        real(rk) :: value
        value = 2.220446049250313d-016
    end function r8_eps
end module huge_lit

program huge_literal
    use huge_lit
    implicit none
    real(kind(1.0d+00)), parameter :: big = 1.0d+300
    real :: s_big, s_eps, s_tiny, other
    s_big = 3.4028235e38
    s_eps = 1.1920929e-7
    s_tiny = 1.17549435e-38
    other = 1.0e30
    print *, r8_huge() == huge(1.0d0), big < r8_huge(), r8_eps() == epsilon(1.0d0)
    print *, s_big == huge(1.0), s_eps == epsilon(1.0), s_tiny == tiny(1.0), other
end program huge_literal
! EMIT-CONTAINS: value = huge(1.0_rk)
! EMIT-CONTAINS: value = epsilon(1.0_rk)
! EMIT-CONTAINS: big = 1.0e300_
! EMIT-CONTAINS: s_big = huge(1.0)
! EMIT-CONTAINS: s_eps = epsilon(1.0)
! EMIT-CONTAINS: s_tiny = tiny(1.0)
! EMIT-CONTAINS: other = 1.0e30
