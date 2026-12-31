! SPDX-License-Identifier: MIT
!> List-directed output fields laid out exactly as gfortran writes them.
!>
!> Measured gfortran rules (see docs/DESIGN.md):
!>   INTEGER(4): right-justified in 11 columns; INTEGER(8): 20 columns.
!>   REAL(4): 9 significant digits; REAL(8): 17. Fixed form when the value,
!>   rounded to that many digits, satisfies 0.1 <= |x| < 10**digits, padded to
!>   12 (REAL(4)) or 20 (REAL(8)) columns plus 4 or 5 trailing blanks. Otherwise
!>   1P E form with a 2-digit (REAL(4)) or 3-digit (REAL(8)) exponent in 16 or
!>   25 columns. Zero prints as "0." followed by digits-1 zeros. Infinity and
!>   NaN are right-justified in 16 or 25 columns without trailing blanks
!>   (in a COMPLEX value an infinity is "Inf").
!>   LOGICAL: "T" or "F".
!> The caller adds the one-blank separator before each item.
module sf_listfmt
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
    use sf_base, only: i8, dp, qp, int_str
    implicit none
    private
    public :: ld_integer, ld_real, ld_real16, ld_logical, ld_complex, ld_complex16, ld_modes
    !> A statement's modes (F2003): DECIMAL='COMMA', SIGN='PLUS', and a
    !> ROUND= mode as an edit descriptor (RU, RD, ...) or ''.
    logical :: ld_comma = .false., ld_plus = .false.
    character(len=2) :: ld_round = ''

contains

    function ld_integer(v, kind) result(s)
        integer(i8), intent(in) :: v
        integer, intent(in) :: kind
        character(:), allocatable :: s
        character(:), allocatable :: buf
        integer :: w
        select case (kind)
        case (1); w = 4
        case (2); w = 6
        case (8); w = 20
        case default; w = 11
        end select
        buf = int_str(v)
        if (ld_plus .and. v >= 0) buf = '+'//buf
        s = repeat(' ', max(0, w - len(buf)))//buf
    end function ld_integer

    subroutine ld_modes(comma, plus, round)
        logical, intent(in) :: comma, plus
        character(*), intent(in) :: round
        ld_comma = comma
        ld_plus = plus
        ld_round = round
    end subroutine ld_modes

    function ld_logical(v) result(s)
        logical, intent(in) :: v
        character(:), allocatable :: s
        if (v) then
            s = 'T'
        else
            s = 'F'
        end if
    end function ld_logical

    !> A COMPLEX value: (re,im) with each part as a REAL item without blanks,
    !> right-justified in 35 (kind 4) or 53 (kind 8) columns.
    function ld_complex(v, kind) result(s)
        complex(dp), intent(in) :: v
        integer, intent(in) :: kind
        character(:), allocatable :: s
        s = '('//part(real(v, kind=dp))//merge(';', ',', ld_comma)//part(aimag(v))//')'
        s = repeat(' ', max(0, merge(53, 35, kind == 8) - len(s)))//s
    contains
        !> A part without blanks; an infinity as "Inf" (with its sign), as
        !> gfortran writes it in a COMPLEX value.
        function part(x) result(p)
            real(dp), intent(in) :: x
            character(:), allocatable :: p
            integer :: k
            p = trim(adjustl(ld_real(x, kind, .true.)))
            k = index(p, 'Infinity')
            if (k > 0) p = p(1:k - 1)//'Inf'
        end function part
    end function ld_complex

    !> With the statement's modes: a decimal comma, a plus sign.
    function ld_real(v, kind, complex_part) result(s)
        real(dp), intent(in) :: v
        integer, intent(in) :: kind
        logical, intent(in), optional :: complex_part
        character(:), allocatable :: s
        integer :: k
        if (present(complex_part)) then
            s = ld_real_point(v, kind, complex_part)
        else
            s = ld_real_point(v, kind)
        end if
        if (ld_plus .and. .not. ieee_is_nan(v)) then
            if (sign(1.0_dp, v) > 0) then
                ! (In place of the blank before the first nonblank.)
                k = verify(s, ' ')
                if (k > 1) then
                    s = s(1:k - 2)//'+'//s(k:)
                else
                    s = '+'//s
                end if
            end if
        end if
        if (ld_comma) then
            k = index(s, '.')
            if (k > 0) s(k:k) = ','
        end if
    end function ld_real

    !> A REAL(16) value as list-directed output writes it: the host's own
    !> field (what follows the blank before an item, up to the next item),
    !> so gfortran's.
    function ld_real16(v) result(s)
        real(qp), intent(in) :: v
        character(:), allocatable :: s
        character(128) :: buf
        integer :: bar
        write (buf, *, sign=merge('plus    ', 'suppress', ld_plus), decimal=merge('comma', 'point', ld_comma)) v, '|'
        bar = index(buf, '|', back=.true.)
        s = buf(2:bar - 2)
    end function ld_real16

    !> A COMPLEX(16) value as list-directed output writes it: the host's own
    !> field, as for REAL(16).
    function ld_complex16(v) result(s)
        complex(qp), intent(in) :: v
        character(:), allocatable :: s
        character(256) :: buf
        integer :: bar
        write (buf, *, sign=merge('plus    ', 'suppress', ld_plus), decimal=merge('comma', 'point', ld_comma)) v, '|'
        bar = index(buf, '|', back=.true.)
        s = buf(2:bar - 2)
    end function ld_complex16

    !> A REAL value v of the given kind as list-directed output writes it,
    !> digit for digit as gfortran does: 9 significant digits for kind 4, 17
    !> for kind 8, in F form for moderate magnitudes, else E form.
    function ld_real_point(v, kind, complex_part) result(s)
        real(dp), intent(in) :: v
        integer, intent(in) :: kind
        ! A part of a COMPLEX value: gfortran gives one more digit in E form.
        logical, intent(in), optional :: complex_part
        character(:), allocatable :: s
        integer :: digits, fixed_width, tail, total, ewidth, e, ios
        character(64) :: buf
        character(:), allocatable :: mant, body, sgn, etext
        logical :: negative

        if (kind == 8) then
            digits = 17; fixed_width = 20; tail = 5; ewidth = 3
        else
            digits = 9; fixed_width = 12; tail = 4; ewidth = 2
        end if
        total = fixed_width + tail

        if (ieee_is_nan(v)) then
            s = pad_left('NaN', total)
            return
        end if
        if (.not. ieee_is_finite(v)) then
            if (v > 0) then
                s = pad_left('Infinity', total)
            else
                s = pad_left('-Infinity', total)
            end if
            return
        end if

        negative = sign(1.0_dp, v) < 0
        sgn = ''
        if (negative) sgn = '-'

        if (v == 0) then
            s = pad_left(sgn//'0.'//repeat('0', digits - 1), fixed_width)//repeat(' ', tail)
            return
        end if

        ! Round to the required significant digits once, then lay out the digits.
        ! (One call of the run-time library: the rest is done here.)
        write (buf, '('//rnd()//'es40.'//int_str(int(digits - 1, kind=i8))//'e4)', iostat=ios) abs(v)
        buf = adjustl(buf)
        ! buf is d.ddddE+eeee
        mant = buf(1:1)//buf(3:digits + 1)
        e = exponent_of(buf(digits + 3:))

        if (e >= -1 .and. e <= digits - 1) then
            if (e == -1) then
                body = '0.'//mant
            else
                body = mant(1:e + 1)//'.'//mant(e + 2:digits)
            end if
            s = pad_left(sgn//body, fixed_width)//repeat(' ', tail)
        else
            if (present(complex_part)) then
                if (complex_part) then
                    write (buf, '('//rnd()//'es40.'//int_str(int(digits, kind=i8))//'e4)', iostat=ios) abs(v)
                    buf = adjustl(buf)
                    mant = buf(1:1)//buf(3:digits + 2)
                    e = exponent_of(buf(digits + 4:))
                    digits = digits + 1
                end if
            end if
            etext = int_str(int(abs(e), kind=i8))
            body = mant(1:1)//'.'//mant(2:digits)//'E'
            if (e < 0) then
                body = body//'-'
            else
                body = body//'+'
            end if
            body = body//repeat('0', max(0, ewidth - len(etext)))//etext
            s = pad_left(sgn//body, total)
        end if
    end function ld_real_point

    !> The exponent in text t, a sign and digits (as ES...E4 writes it),
    !> followed by blanks.
    pure integer function exponent_of(t) result(e)
        character(*), intent(in) :: t
        integer :: k
        e = 0
        do k = 2, len(t)
            if (t(k:k) < '0' .or. t(k:k) > '9') exit
            e = 10*e + (iachar(t(k:k)) - iachar('0'))
        end do
        if (t(1:1) == '-') e = -e
    end function exponent_of

    !> The ROUND= mode, as the start of a host format.
    function rnd() result(s)
        character(:), allocatable :: s
        s = ''
        if (len_trim(ld_round) > 0) s = trim(ld_round)//','
    end function rnd

    function pad_left(t, w) result(s)
        character(*), intent(in) :: t
        integer, intent(in) :: w
        character(:), allocatable :: s
        s = repeat(' ', max(0, w - len(t)))//t
    end function pad_left

end module sf_listfmt
