! A double-precision literal (1.0d+00, 2.5d-3) written with the name the
! source gives the kind of double precision, where one is visible: rk of
! rk = kind(1.0d+00) as Burkardt writes it, in a procedure or from its
! module, 1.0_rk and 2.5e-3_rk, the same value, whose kind follows rk.
! Not in the definition of the kind itself, kind(1.0d+00), nor complex
! kind((1.0d+00, 1.0d+00)).
module kind_literals_m
    implicit none
    integer, parameter, private :: rk = kind(1.0d+00)
contains
    function half(x) result(h)
        real(kind=rk), intent(in) :: x
        real(kind=rk) :: h
        h = 0.5d+00*x + 2.5d-3
    end function half
end module kind_literals_m

subroutine scale(x)
    implicit none
    integer, parameter :: ck = kind((1.0d+00, 1.0d+00)), rk = kind(1.0d+00)
    real(kind=rk), intent(inout) :: x
    complex(kind=ck) :: z
    z = (1.0d+00, 2.0d+00)
    x = 3.0d+00*x + real(z, kind=rk)
end subroutine scale

program kind_literals
    use kind_literals_m
    implicit none
    integer, parameter :: rk = kind(1.0d+00)
    real(kind=rk) :: y
    y = 1.0d+00
    call scale(y)
    print *, half(y)
end program kind_literals
! EMIT-CONTAINS: rk = kind(1.0d+00)
! EMIT-CONTAINS: ck = kind((1.0d+00, 1.0d+00))
! EMIT-CONTAINS: h = 0.5_rk*x + 2.5e-3_rk
! EMIT-CONTAINS: z = (1.0_rk, 2.0_rk)
! EMIT-CONTAINS: y = 1.0_rk
