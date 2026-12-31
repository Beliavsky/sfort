!> The half-revolution trigonometric functions of Fortran 2023 (SINPI ...
!> ATAN2PI) for the VM, of kinds 4 and 8, and the degree ones (SIND ...
!> ATAND), computed the same way.
!>
!> By default they are computed here, in Fortran: in extended precision
!> (80-bit, in hardware on x86), and in quadruple precision (in software,
!> slow) only for the few arguments whose value is too near a tie for that
!> to settle the rounding (about 1 in 100). They are exact at the multiples
!> of 1/4 (and the zeros and infinities) and elsewhere correctly rounded
!> (checked against 200-bit arithmetic). A call takes about 200 ns, against
!> 25 ns for the C library's sinpi, but in sfort a call of SINPI takes about
!> 1 microsecond either way: the interpreter's cost dominates.
!>
!> Built with -DSFORT_LIBM_PI (fpm build --flag "-DSFORT_LIBM_PI"), they are
!> gfortran's intrinsics instead, which call the C library's sinpi,
!> sinpif, ... (C23). A C library without them, such as glibc 2.35 of Ubuntu
!> 22.04, cannot link that build; and gfortran's run-time values are not
!> always correctly rounded (tanpi(0.25d0) is 0.99999999999999989 with
!> gfortran 17 on Windows: docs/compiler-bugs.md). This file is preprocessed
!> (.F90) for that choice only.
module sf_pi_math
    use sf_base, only: sp, dp
    use, intrinsic :: iso_fortran_env, only: real128, int64
    implicit none
    private
    public :: sf_sinpi, sf_cospi, sf_tanpi, sf_asinpi, sf_acospi, sf_atanpi, sf_atan2pi
    public :: sf_sind, sf_cosd, sf_tand, sf_asind, sf_acosd, sf_atand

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
    interface sf_sind
        module procedure sind4, sind8
    end interface
    interface sf_cosd
        module procedure cosd4, cosd8
    end interface
    interface sf_tand
        module procedure tand4, tand8
    end interface
    interface sf_asind
        module procedure asind4, asind8
    end interface
    interface sf_acosd
        module procedure acosd4, acosd8
    end interface
    interface sf_atand
        module procedure atand4, atand8
    end interface

#ifndef SFORT_LIBM_PI
    !> Extended precision (80 bits on x86, in hardware; else quadruple), and
    !> quadruple precision (in software) for the rare values near a tie.
    integer, parameter :: qp = real128, xp = selected_real_kind(18)
    real(qp), parameter :: piq = 3.14159265358979323846264338327950288_qp
    real(xp), parameter :: pix = 3.14159265358979323846264338327950288_xp
    !> (OP_DEG + one of these: the same in degrees.)
    integer, parameter :: OP_SIN = 1, OP_COS = 2, OP_TAN = 3, OP_COT = 4, OP_ASIN = 5, OP_ACOS = 6, &
                          OP_ATAN = 7, OP_ATAN2 = 8, OP_DEG = 10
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
    elemental real(sp) function sind4(x) result(r)
        real(sp), intent(in) :: x
        r = sind(x)
    end function sind4
    elemental real(dp) function sind8(x) result(r)
        real(dp), intent(in) :: x
        r = sind(x)
    end function sind8
    elemental real(sp) function cosd4(x) result(r)
        real(sp), intent(in) :: x
        r = cosd(x)
    end function cosd4
    elemental real(dp) function cosd8(x) result(r)
        real(dp), intent(in) :: x
        r = cosd(x)
    end function cosd8
    elemental real(sp) function tand4(x) result(r)
        real(sp), intent(in) :: x
        r = tand(x)
    end function tand4
    elemental real(dp) function tand8(x) result(r)
        real(dp), intent(in) :: x
        r = tand(x)
    end function tand8
    elemental real(sp) function asind4(x) result(r)
        real(sp), intent(in) :: x
        r = asind(x)
    end function asind4
    elemental real(dp) function asind8(x) result(r)
        real(dp), intent(in) :: x
        r = asind(x)
    end function asind8
    elemental real(sp) function acosd4(x) result(r)
        real(sp), intent(in) :: x
        r = acosd(x)
    end function acosd4
    elemental real(dp) function acosd8(x) result(r)
        real(dp), intent(in) :: x
        r = acosd(x)
    end function acosd8
    elemental real(sp) function atand4(x) result(r)
        real(sp), intent(in) :: x
        r = atand(x)
    end function atand4
    elemental real(dp) function atand8(x) result(r)
        real(dp), intent(in) :: x
        r = atand(x)
    end function atand8
#else
    ! ------------------------------------------------------ in Fortran (default)
    !> Kind 4: computed in kind 8, then rounded.
    elemental real(sp) function sinpi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(sinpi8(real(x, kind=dp)), kind=sp)
    end function sinpi4
    elemental real(sp) function cospi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(cospi8(real(x, kind=dp)), kind=sp)
    end function cospi4
    elemental real(sp) function tanpi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(tanpi8(real(x, kind=dp)), kind=sp)
    end function tanpi4
    elemental real(sp) function asinpi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(asinpi8(real(x, kind=dp)), kind=sp)
    end function asinpi4
    elemental real(sp) function acospi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(acospi8(real(x, kind=dp)), kind=sp)
    end function acospi4
    elemental real(sp) function atanpi4(x) result(r)
        real(sp), intent(in) :: x
        r = real(atanpi8(real(x, kind=dp)), kind=sp)
    end function atanpi4
    elemental real(sp) function atan2pi4(y, x) result(r)
        real(sp), intent(in) :: y, x
        r = real(atan2pi8(real(y, kind=dp), real(x, kind=dp)), kind=sp)
    end function atan2pi4
    elemental real(sp) function sind4(x) result(r)
        real(sp), intent(in) :: x
        r = real(sind8(real(x, kind=dp)), kind=sp)
    end function sind4
    elemental real(sp) function cosd4(x) result(r)
        real(sp), intent(in) :: x
        r = real(cosd8(real(x, kind=dp)), kind=sp)
    end function cosd4
    elemental real(sp) function tand4(x) result(r)
        real(sp), intent(in) :: x
        r = real(tand8(real(x, kind=dp)), kind=sp)
    end function tand4
    elemental real(sp) function asind4(x) result(r)
        real(sp), intent(in) :: x
        r = real(asind8(real(x, kind=dp)), kind=sp)
    end function asind4
    elemental real(sp) function acosd4(x) result(r)
        real(sp), intent(in) :: x
        r = real(acosd8(real(x, kind=dp)), kind=sp)
    end function acosd4
    elemental real(sp) function atand4(x) result(r)
        real(sp), intent(in) :: x
        r = real(atand8(real(x, kind=dp)), kind=sp)
    end function atand4

    !> x = n/2 + f, with t = x reduced to [-1, 1] (exactly: x - 2*anint(x/2))
    !> and f in [-1/4, 1/4] (exact too); q = n modulo 4, the quarter
    !> revolution.
    elemental subroutine quarter(x, q, f)
        real(dp), intent(in) :: x
        integer, intent(out) :: q
        real(dp), intent(out) :: f
        real(dp) :: t
        integer :: n
        t = x - 2*anint(x/2)
        n = nint(2*t)
        f = t - n*0.5_dp
        q = modulo(n, 4)
    end subroutine quarter

    !> The value of function op at a (and b) in quadruple precision: op =
    !> OP_SIN sin(pi*a), OP_COS cos(pi*a), OP_TAN tan(pi*a), OP_COT
    !> 1/tan(pi*a), OP_ASIN asin(a)/pi, OP_ACOS acos(a)/pi, OP_ATAN
    !> atan(a)/pi, OP_ATAN2 atan2(a, b)/pi; OP_DEG + op the same with pi/180
    !> for pi (a and the results in degrees).
    elemental real(qp) function evq(op, a, b) result(v)
        integer, intent(in) :: op
        real(dp), intent(in) :: a, b
        real(qp) :: u
        u = merge(piq/180, piq, op > OP_DEG)
        select case (modulo(op, OP_DEG))
        case (OP_SIN); v = sin(u*real(a, kind=qp))
        case (OP_COS); v = cos(u*real(a, kind=qp))
        case (OP_TAN); v = tan(u*real(a, kind=qp))
        case (OP_COT); v = 1/tan(u*real(a, kind=qp))
        case (OP_ASIN); v = asin(real(a, kind=qp))/u
        case (OP_ACOS); v = acos(real(a, kind=qp))/u
        case (OP_ATAN); v = atan(real(a, kind=qp))/u
        case default; v = atan2(real(a, kind=qp), real(b, kind=qp))/u
        end select
    end function evq

    !> The same in extended precision.
    elemental real(xp) function evx(op, a, b) result(v)
        integer, intent(in) :: op
        real(dp), intent(in) :: a, b
        real(xp) :: u
        u = merge(pix/180, pix, op > OP_DEG)
        select case (modulo(op, OP_DEG))
        case (OP_SIN); v = sin(u*real(a, kind=xp))
        case (OP_COS); v = cos(u*real(a, kind=xp))
        case (OP_TAN); v = tan(u*real(a, kind=xp))
        case (OP_COT); v = 1/tan(u*real(a, kind=xp))
        ! (From (1 - a)(1 + a), exact: asin and acos of extended precision
        ! lose accuracy near 1, from 1 - a**2.)
        case (OP_ASIN); v = atan2(real(a, kind=xp), sqrt((1 - real(a, kind=xp))*(1 + real(a, kind=xp))))/u
        case (OP_ACOS); v = atan2(sqrt((1 - real(a, kind=xp))*(1 + real(a, kind=xp))), real(a, kind=xp))/u
        case (OP_ATAN); v = atan(real(a, kind=xp))/u
        case default; v = atan2(real(a, kind=xp), real(b, kind=xp))/u
        end select
    end function evx

    !> Function op at a (and b), rounded to kind 8: computed in extended
    !> precision, and again in quadruple precision when that value is too
    !> near a point halfway between two numbers of kind 8 (its error, a few
    !> units in its last place, could decide the rounding), or a power of 2.
    !> (Where extended precision is quadruple, as on ARM, once.)
    !> (The test from the bits of r: e its biased exponent, so that half a
    !> unit in its last place is 2**(e - 1023 - 53), and a zero fraction a
    !> power of 2; the error of y is bounded by 8 units in its last place,
    !> |y|*2**(-60). FRACTION and SPACING are library calls, too slow here.)
    elemental real(dp) function fin(op, a, b) result(r)
        integer, intent(in) :: op
        real(dp), intent(in) :: a, b
        real(xp), parameter :: tol = 2.0_xp**(-60)
        integer(int64), parameter :: fraction_bits = ishft(1_int64, 52) - 1
        real(xp) :: y, half
        integer(int64) :: bits
        integer :: e
        y = evx(op, a, b)
        r = real(y, kind=dp)
        if (xp == qp .or. r == 0 .or. .not. abs(r) <= huge(r)) return
        bits = transfer(r, 0_int64)
        e = int(iand(ishft(bits, -52), 2047_int64))
        if (iand(bits, fraction_bits) == 0 .or. e <= 54) then
            r = real(evq(op, a, b), kind=dp)
            return
        end if
        half = real(transfer(ishft(int(e - 53, kind=int64), 52), 0.0_dp), kind=xp)
        if (abs(abs(y - real(r, kind=xp)) - half) <= abs(y)*tol) r = real(evq(op, a, b), kind=dp)
    end function fin

    elemental real(dp) function sinpi8(x) result(r)
        real(dp), intent(in) :: x
        real(dp) :: f
        integer :: q
        if (.not. abs(x) <= huge(x)) then
            r = sin(x)
            return
        end if
        call quarter(x, q, f)
        select case (q)
        case (0); r = fin(OP_SIN, f, 0.0_dp)
        case (1); r = fin(OP_COS, f, 0.0_dp)
        case (2); r = -fin(OP_SIN, f, 0.0_dp)
        case default; r = -fin(OP_COS, f, 0.0_dp)
        end select
        ! (At an integer, a zero of the sign of x.)
        if (r == 0) r = sign(0.0_dp, x)
    end function sinpi8

    elemental real(dp) function cospi8(x) result(r)
        real(dp), intent(in) :: x
        real(dp) :: f
        integer :: q
        if (.not. abs(x) <= huge(x)) then
            r = cos(x)
            return
        end if
        call quarter(x, q, f)
        select case (q)
        case (0); r = fin(OP_COS, f, 0.0_dp)
        case (1); r = -fin(OP_SIN, f, 0.0_dp)
        case (2); r = -fin(OP_COS, f, 0.0_dp)
        case default; r = fin(OP_SIN, f, 0.0_dp)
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
            r = fin(OP_TAN, u, 0.0_dp)
            if (r == 0) r = sign(0.0_dp, x)
        else
            ! (Near the pole: the cotangent of the exact complement.)
            r = sign(1.0_dp, u)*fin(OP_COT, 0.5_dp - abs(u), 0.0_dp)
        end if
    end function tanpi8

    elemental real(dp) function asinpi8(x) result(r)
        real(dp), intent(in) :: x
        if (abs(x) == 1) then
            r = sign(0.5_dp, x)
        else if (x == 0) then
            r = x
        else
            r = fin(OP_ASIN, x, 0.0_dp)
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
            r = fin(OP_ACOS, x, 0.0_dp)
        end if
    end function acospi8

    elemental real(dp) function atanpi8(x) result(r)
        real(dp), intent(in) :: x
        if (abs(x) == 1) then
            r = sign(0.25_dp, x)
        else if (abs(x) > huge(x)) then
            r = sign(0.5_dp, x)
        else if (x == 0) then
            r = x
        else
            r = fin(OP_ATAN, x, 0.0_dp)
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
            r = fin(OP_ATAN2, y, x)
        end if
    end function atan2pi8

    ! ---------------------------------------------------------- degrees
    !> x reduced exactly: t = mod(x, 360), in (-360, 360), = 90*n + f, f in
    !> [-45, 45] (t - 90*n is exact: below 45 n is 0, above it the unit in
    !> the last place of t is at least 2**(-47)); q = n modulo 4.
    elemental real(dp) function sind8(x) result(r)
        real(dp), intent(in) :: x
        real(dp) :: t, f
        integer :: n
        if (.not. abs(x) <= huge(x)) then
            r = sin(x)
            return
        end if
        ! (Of |x|, with the sign of x after: odd, as gfortran's, whose zeros
        ! are sind(180) -0, sind(-180) +0.)
        t = mod(abs(x), 360.0_dp)
        n = nint(t/90)
        f = t - 90*n
        select case (modulo(n, 4))
        case (0); r = fin(OP_DEG + OP_SIN, f, 0.0_dp)
        case (1); r = fin(OP_DEG + OP_COS, f, 0.0_dp)
        case (2); r = -fin(OP_DEG + OP_SIN, f, 0.0_dp)
        case default; r = -fin(OP_DEG + OP_COS, f, 0.0_dp)
        end select
        if (sign(1.0_dp, x) < 0) r = -r
    end function sind8

    elemental real(dp) function cosd8(x) result(r)
        real(dp), intent(in) :: x
        real(dp) :: t, f
        integer :: n
        if (.not. abs(x) <= huge(x)) then
            r = cos(x)
            return
        end if
        t = mod(x, 360.0_dp)
        n = nint(t/90)
        f = t - 90*n
        select case (modulo(n, 4))
        case (0); r = fin(OP_DEG + OP_COS, f, 0.0_dp)
        case (1); r = -fin(OP_DEG + OP_SIN, f, 0.0_dp)
        case (2); r = -fin(OP_DEG + OP_COS, f, 0.0_dp)
        case default; r = fin(OP_DEG + OP_SIN, f, 0.0_dp)
        end select
        if (r == 0) r = 0
    end function cosd8

    elemental real(dp) function tand8(x) result(r)
        real(dp), intent(in) :: x
        real(dp) :: t, u
        if (.not. abs(x) <= huge(x)) then
            r = tan(x)
            return
        end if
        t = mod(x, 360.0_dp)
        if (abs(t) == 90 .or. abs(t) == 270) then
            ! (The poles: +Inf at 90 and -270, -Inf at 270 and -90.)
            r = merge(1, -1, t == 90 .or. t == -270)*huge(x)*2
            return
        end if
        ! u = t reduced to (-90, 90) (exactly: |t| above 90 and below 360).
        u = mod(x, 180.0_dp)
        if (u > 90) then
            u = u - 180
        else if (u < -90) then
            u = u + 180
        end if
        if (abs(u) == 45) then
            r = sign(1.0_dp, u)
        else if (abs(u) < 45) then
            r = fin(OP_DEG + OP_TAN, u, 0.0_dp)
            if (r == 0) r = sign(0.0_dp, x)
        else
            ! (Near the pole: the cotangent of the exact complement.)
            r = sign(1.0_dp, u)*fin(OP_DEG + OP_COT, 90 - abs(u), 0.0_dp)
        end if
    end function tand8

    elemental real(dp) function asind8(x) result(r)
        real(dp), intent(in) :: x
        if (abs(x) == 1) then
            r = sign(90.0_dp, x)
        else if (x == 0) then
            r = x
        else
            r = fin(OP_DEG + OP_ASIN, x, 0.0_dp)
        end if
    end function asind8

    elemental real(dp) function acosd8(x) result(r)
        real(dp), intent(in) :: x
        if (x == 1) then
            r = 0
        else if (x == -1) then
            r = 180
        else if (x == 0) then
            r = 90
        else
            r = fin(OP_DEG + OP_ACOS, x, 0.0_dp)
        end if
    end function acosd8

    elemental real(dp) function atand8(x) result(r)
        real(dp), intent(in) :: x
        if (abs(x) == 1) then
            r = sign(45.0_dp, x)
        else if (abs(x) > huge(x)) then
            r = sign(90.0_dp, x)
        else if (x == 0) then
            r = x
        else
            r = fin(OP_DEG + OP_ATAN, x, 0.0_dp)
        end if
    end function atand8
#endif
end module sf_pi_math
