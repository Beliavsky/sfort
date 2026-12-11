! The half-revolution trigonometric functions of Fortran 2023 (SINPI ...
! ATAN2PI) for the VM, of kinds 4 and 8.
!
! By default they are computed here, in Fortran, in quadruple precision
! and then rounded: exact at the multiples of 1/4 (and the zeros and
! infinities), elsewhere correctly rounded but for rare halfway cases.
!
! Built with -DSFORT_LIBM_PI (fpm build --flag "-DSFORT_LIBM_PI"), they are
! gfortran's intrinsics instead, which call the C library's sinpi,
! sinpif, ... (C23). A C library without them, such as glibc 2.35 of Ubuntu
! 22.04, cannot link that build; and gfortran's run-time values are not
! always correctly rounded (tanpi(0.25d0) is 0.99999999999999989 with
! gfortran 17 on Windows: docs/compiler-bugs.md). This file is preprocessed
! (.F90) for that choice only.
module sf_pi_math
    use sf_base, only: sp, dp
    use, intrinsic :: iso_fortran_env, only: real128
    implicit none
    private
    public :: sf_sinpi, sf_cospi, sf_tanpi, sf_asinpi, sf_acospi, sf_atanpi, sf_atan2pi

    interface sf_sinpi
        module procedure sinpi4, sinpi8
    end interface
    interface sf_cospi
        module procedure cospi4, cospi8
    end interface
    interface sf_tanpi
        module procedure tanpi4, tanpi8
    end interface
    interface sf_asinpi
        module procedure asinpi4, asinpi8
    end interface
    interface sf_acospi
        module procedure acospi4, acospi8
    end interface
    interface sf_atanpi
        module procedure atanpi4, atanpi8
    end interface
    interface sf_atan2pi
        module procedure atan2pi4, atan2pi8
    end interface

#ifndef SFORT_LIBM_PI
    ! (Computed in quadruple precision, then rounded: correctly rounded but
    ! for rare halfway cases.)
    integer, parameter :: qp = real128
    real(qp), parameter :: pi = 3.14159265358979323846264338327950288_qp
#endif

contains

#ifdef SFORT_LIBM_PI
    ! -------------------------------------- the intrinsics (-DSFORT_LIBM_PI)
    elemental real(sp) function sinpi4(x) result(r)
        real(sp), intent(in) :: x
        r = sinpi(x)
    end function sinpi4
    elemental real(dp) function sinpi8(x) result(r)
        real(dp), intent(in) :: x
        r = sinpi(x)
    end function sinpi8
    elemental real(sp) function cospi4(x) result(r)
        real(sp), intent(in) :: x
        r = cospi(x)
    end function cospi4
    elemental real(dp) function cospi8(x) result(r)
        real(dp), intent(in) :: x
        r = cospi(x)
    end function cospi8
    elemental real(sp) function tanpi4(x) result(r)
        real(sp), intent(in) :: x
        r = tanpi(x)
    end function tanpi4
    elemental real(dp) function tanpi8(x) result(r)
        real(dp), intent(in) :: x
        r = tanpi(x)
    end function tanpi8
    elemental real(sp) function asinpi4(x) result(r)
        real(sp), intent(in) :: x
        r = asinpi(x)
    end function asinpi4
    elemental real(dp) function asinpi8(x) result(r)
        real(dp), intent(in) :: x
        r = asinpi(x)
    end function asinpi8
    elemental real(sp) function acospi4(x) result(r)
        real(sp), intent(in) :: x
        r = acospi(x)
    end function acospi4
    elemental real(dp) function acospi8(x) result(r)
        real(dp), intent(in) :: x
        r = acospi(x)
    end function acospi8
    elemental real(sp) function atanpi4(x) result(r)
        real(sp), intent(in) :: x
        r = atanpi(x)
    end function atanpi4
    elemental real(dp) function atanpi8(x) result(r)
        real(dp), intent(in) :: x
        r = atanpi(x)
    end function atanpi8
    elemental real(sp) function atan2pi4(y, x) result(r)
        real(sp), intent(in) :: y, x
        r = atan2pi(y, x)
    end function atan2pi4
    elemental real(dp) function atan2pi8(y, x) result(r)
        real(dp), intent(in) :: y, x
        r = atan2pi(y, x)
    end function atan2pi8
#else
    ! ------------------------------------------------------ in Fortran (default)
    ! Kind 4: computed in kind 8, then rounded.
    elemental real(sp) function sinpi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(sinpi8(real(x, dp)), sp)
    end function sinpi4
    elemental real(sp) function cospi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(cospi8(real(x, dp)), sp)
    end function cospi4
    elemental real(sp) function tanpi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(tanpi8(real(x, dp)), sp)
    end function tanpi4
    elemental real(sp) function asinpi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(asinpi8(real(x, dp)), sp)
    end function asinpi4
    elemental real(sp) function acospi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(acospi8(real(x, dp)), sp)
    end function acospi4
    elemental real(sp) function atanpi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(atanpi8(real(x, dp)), sp)
    end function atanpi4
    elemental real(sp) function atan2pi4(y, x) result(r)
        real(sp), intent(in) :: y, x
        r = real(atan2pi8(real(y, dp), real(x, dp)), sp)
    end function atan2pi4

    ! x = n/2 + f, with t = x reduced to [-1, 1] (exactly: x - 2*anint(x/2))
    ! and f in [-1/4, 1/4]; q = n modulo 4, the quarter revolution.
    elemental subroutine quarter(x, q, f)
        real(dp), intent(in) :: x
        integer, intent(out) :: q
        real(qp), intent(out) :: f
        real(dp) :: t
        integer :: n
        t = x - 2*anint(x/2)
        n = nint(2*t)
        f = real(t - n*0.5_dp, qp)
        q = modulo(n, 4)
    end subroutine quarter

    elemental real(dp) function sinpi8(x) result(r)
        real(dp), intent(in) :: x
        real(qp) :: f
        integer :: q
        if (.not. abs(x) <= huge(x)) then
            r = sin(x)
            return
        end if
        call quarter(x, q, f)
        select case (q)
        case (0); r = real(sin(pi*f), dp)
        case (1); r = real(cos(pi*f), dp)
        case (2); r = -real(sin(pi*f), dp)
        case default; r = -real(cos(pi*f), dp)
        end select
        ! (At an integer, a zero of the sign of x.)
        if (r == 0) r = sign(0.0_dp, x)
    end function sinpi8

    elemental real(dp) function cospi8(x) result(r)
        real(dp), intent(in) :: x
        real(qp) :: f
        integer :: q
        if (.not. abs(x) <= huge(x)) then
            r = cos(x)
            return
        end if
        call quarter(x, q, f)
        select case (q)
        case (0); r = real(cos(pi*f), dp)
        case (1); r = -real(sin(pi*f), dp)
        case (2); r = -real(cos(pi*f), dp)
        case default; r = real(sin(pi*f), dp)
        end select
        ! (At a half-integer, +0.)
        if (r == 0) r = 0
    end function cospi8

    elemental real(dp) function tanpi8(x) result(r)
        real(dp), intent(in) :: x
        real(dp) :: u
        if (.not. abs(x) <= huge(x)) then
            r = tan(x)
            return
        end if
        ! Of period 1: u = x reduced to [-1/2, 1/2].
        u = x - anint(x)
        if (abs(u) == 0.25_dp) then
            r = sign(1.0_dp, u)
        else if (abs(u) == 0.5_dp) then
            r = sign(huge(x), u)*2
        else if (abs(u) <= 0.25_dp) then
            r = real(tan(pi*real(u, qp)), dp)
            if (r == 0) r = sign(0.0_dp, x)
        else
            ! (Near the pole: the cotangent of the exact complement.)
            r = real(sign(1.0_qp, real(u, qp))/tan(pi*real(0.5_dp - abs(u), qp)), dp)
        end if
    end function tanpi8

    elemental real(dp) function asinpi8(x) result(r)
        real(dp), intent(in) :: x
        if (abs(x) == 1) then
            r = sign(0.5_dp, x)
        else
            r = real(asin(real(x, qp))/pi, dp)
        end if
    end function asinpi8

    elemental real(dp) function acospi8(x) result(r)
        real(dp), intent(in) :: x
        if (x == 1) then
            r = 0
        else if (x == -1) then
            r = 1
        else if (x == 0) then
            r = 0.5_dp
        else
            r = real(acos(real(x, qp))/pi, dp)
        end if
    end function acospi8

    elemental real(dp) function atanpi8(x) result(r)
        real(dp), intent(in) :: x
        if (abs(x) == 1) then
            r = sign(0.25_dp, x)
        else if (abs(x) > huge(x)) then
            r = sign(0.5_dp, x)
        else
            r = real(atan(real(x, qp))/pi, dp)
        end if
    end function atanpi8

    elemental real(dp) function atan2pi8(y, x) result(r)
        real(dp), intent(in) :: y, x
        if (abs(y) == abs(x) .and. y /= 0 .and. abs(x) <= huge(x)) then
            ! (On the diagonals: exact quarters.)
            if (x > 0) then
                r = sign(0.25_dp, y)
            else
                r = sign(0.75_dp, y)
            end if
        else
            r = real(atan2(real(y, qp), real(x, qp))/pi, dp)
        end if
    end function atan2pi8
#endif
end module sf_pi_math
