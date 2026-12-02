! SFORT-OPTIONS: --no-native
! With --no-native the module marked !$sfort native is interpreted like any
! other, so sfort's checks apply inside it.
!$sfort native
module kernels
    implicit none
    integer, parameter :: dp = kind(1.0d0)
contains
    function poly_mean(n) result(r)
        integer, intent(in) :: n
        real(dp) :: r, x, s
        integer :: i
        x = 0.25_dp
        s = 0.0_dp
        do i = 1, n
            x = 0.999999_dp*x + 0.000001_dp
            s = s + x*x + 2.0_dp*x + 1.0_dp
        end do
        r = s/n
    end function poly_mean

    subroutine scale(x, f)
        real, intent(inout) :: x(:)
        real, intent(in) :: f
        x = x*f
    end subroutine scale
end module kernels

program main
    use kernels
    implicit none
    real :: a(4) = [1.0, 2.0, 3.0, 4.0]
    print *, poly_mean(1000)
    call scale(a, 0.5)
    print *, a
end program main
