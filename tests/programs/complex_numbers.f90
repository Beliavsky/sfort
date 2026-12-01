module cplx_ops
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    complex(dp), parameter :: im = (0.0_dp, 1.0_dp)
    type :: phasor
        complex :: z = (1.0, 0.0)
        real :: w = 2.0
    end type phasor
contains
    pure complex(dp) function rotate(z, theta) result(r)
        complex(dp), intent(in) :: z
        real(dp), intent(in) :: theta
        r = z * exp(im * theta)
    end function rotate

    subroutine roots(a, b, c, r1, r2)
        real(dp), intent(in) :: a, b, c
        complex(dp), intent(out) :: r1, r2
        complex(dp) :: d
        d = sqrt(cmplx(b*b - 4*a*c, 0.0_dp, dp))
        r1 = (-b + d) / (2*a)
        r2 = (-b - d) / (2*a)
    end subroutine roots

    function dft(x) result(y)
        complex(dp), intent(in) :: x(:)
        complex(dp) :: y(size(x))
        integer :: j, k, n
        real(dp), parameter :: pi = acos(-1.0_dp)
        n = size(x)
        do k = 1, n
            y(k) = 0
            do j = 1, n
                y(k) = y(k) + x(j) * exp(-2 * pi * im * (j - 1) * (k - 1) / n)
            end do
        end do
    end function dft

    recursive function cpow(z, n) result(r)
        complex, intent(in) :: z
        integer, intent(in) :: n
        complex :: r
        if (n == 0) then
            r = (1.0, 0.0)
        else
            r = z * cpow(z, n - 1)
        end if
    end function cpow
end module cplx_ops

program complex_numbers
    use cplx_ops
    implicit none
    complex :: z, w, za(4), zm(2, 2)
    complex(dp) :: zd, r1, r2, x(4), y(4)
    double complex :: dz
    type(phasor) :: ph
    real :: r
    integer :: i
    logical :: same
    z = (3.0, 4.0)
    w = (1.0, -2.0)
    print *, z + w, z - w, z * w, z / w
    print *, -z, abs(z), real(z), aimag(z), conjg(z)
    print *, z ** 2, z ** (-1), z ** 0.5, z ** w, 2.0 ** w
    print *, z + 1, 2 * z, z / 2.0, 1.5d0 * z
    print *, z == (3.0, 4.0), z /= w, z == 3
    print *, sqrt(z), exp(w), log(z), sin(w), cos(w), tan(w)
    print *, sinh(w), cosh(w), tanh(w)
    print *, cmplx(1.0, 2.0), cmplx(1.5d0), cmplx(2, 3), cmplx(1d0, 2d0, kind=dp), cmplx(z, kind=dp)
    print *, int(z), nint(real(z)), dble(z), real(z, dp), kind(z), kind(zd)
    print *, precision(z), range(zd)
    zd = (1.0_dp, 2.0_dp)
    print *, rotate(zd, acos(-1.0_dp) / 2)
    call roots(1.0_dp, 2.0_dp, 5.0_dp, r1, r2)
    print *, r1, r2
    call roots(1.0_dp, -3.0_dp, 2.0_dp, r1, r2)
    print *, r1, r2
    x = [(1.0_dp, 0.0_dp), (0.0_dp, 0.0_dp), (-1.0_dp, 0.0_dp), (0.0_dp, 0.0_dp)]
    y = dft(x)
    print '(4("(", f7.3, ",", f7.3, ") "))', y
    za = [(1.0, 1.0), (2.0, -1.0), (0.5, 0.5), (-1.0, 3.0)]
    print *, sum(za), product(za)
    print *, dot_product(za, za), dot_product(za(1:2), [(1.0, 0.0), (0.0, 1.0)])
    print *, za * 2 + (1.0, 0.0)
    print *, abs(za)
    print *, real(za), aimag(za)
    print *, conjg(za(2:3))
    zm = reshape(za, [2, 2])
    print *, matmul(zm, zm)
    print *, matmul(zm, za(1:2))
    print *, transpose(zm)
    print *, size(za), shape(zm)
    print *, cpow((0.0, 1.0), 4), cpow((1.0, 1.0), 3)
    dz = (2d0, -1d0)
    print *, dz, dz * dz
    print *, ph%z, ph%w
    ph%z = ph%z * (0.0, 1.0)
    print *, ph
    r = 2.5
    z = r
    print *, z
    z = (1, 2)
    r = z
    i = z
    print *, r, i
    same = cmplx(0.1, 0.2) == (0.1, 0.2)
    print *, same
    print '(2f10.4)', za
    print '(a, es12.4, sp, es12.4, a)', 'z = ', (1.25e-3, -7.5e4), 'i'
    write (*, '(*(g0, 1x))') (1.0, 2.0), 3
end program complex_numbers
