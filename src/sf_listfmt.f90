! SPDX-License-Identifier: MIT
! List-directed output fields laid out exactly as gfortran writes them.
!
! Measured gfortran rules (see docs/DESIGN.md):
!   INTEGER(4): right-justified in 11 columns; INTEGER(8): 20 columns.
!   REAL(4): 9 significant digits; REAL(8): 17. Fixed form when the value,
!   rounded to that many digits, satisfies 0.1 <= |x| < 10**digits, padded to
!   12 (REAL(4)) or 20 (REAL(8)) columns plus 4 or 5 trailing blanks. Otherwise
!   1P E form with a 2-digit (REAL(4)) or 3-digit (REAL(8)) exponent in 16 or
!   25 columns. Zero prints as "0." followed by digits-1 zeros. Infinity and
!   NaN are right-justified in 16 or 25 columns without trailing blanks.
!   LOGICAL: "T" or "F".
! The caller adds the one-blank separator before each item.
module sf_listfmt
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
    use sf_base, only: i8, dp
    implicit none
    private
    public :: ld_integer, ld_real, ld_logical, ld_complex

contains

    function ld_integer(v, kind) result(s)
        integer(i8), intent(in) :: v
        integer, intent(in) :: kind
        character(:), allocatable :: s
        character(24) :: buf
        integer :: w
        if (kind == 8) then
            w = 20
        else
            w = 11
        end if
        write (buf, '(i0)') v
        s = repeat(' ', max(0, w - len_trim(buf)))//trim(buf)
    end function ld_integer

    function ld_logical(v) result(s)
        logical, intent(in) :: v
        character(:), allocatable :: s
        if (v) then
            s = 'T'
        else
            s = 'F'
        end if
    end function ld_logical

    ! A COMPLEX value: (re,im) with each part as a REAL item without blanks,
    ! right-justified in 35 (kind 4) or 53 (kind 8) columns.
    function ld_complex(v, kind) result(s)
        complex(dp), intent(in) :: v
        integer, intent(in) :: kind
        character(:), allocatable :: s
        s = '('//trim(adjustl(ld_real(real(v, dp), kind, .true.)))//','// &
            trim(adjustl(ld_real(aimag(v), kind, .true.)))//')'
        s = repeat(' ', max(0, merge(53, 35, kind == 8) - len(s)))//s
    end function ld_complex

    function ld_real(v, kind, complex_part) result(s)
        real(dp), intent(in) :: v
        integer, intent(in) :: kind
        ! A part of a COMPLEX value: gfortran gives one more digit in E form.
        logical, intent(in), optional :: complex_part
        character(:), allocatable :: s
        integer :: digits, fixed_width, tail, total, ewidth, e, ios
        character(64) :: buf, fmt
        character(:), allocatable :: mant, body, sgn
        character(8) :: ebuf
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
        write (fmt, '(a,i0,a)') '(es40.', digits - 1, 'e4)'
        write (buf, fmt, iostat=ios) abs(v)
        buf = adjustl(buf)
        ! buf is d.ddddE+eeee
        mant = buf(1:1)//buf(3:digits + 1)
        read (buf(digits + 3:), '(i5)') e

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
                    write (fmt, '(a,i0,a)') '(es40.', digits, 'e4)'
                    write (buf, fmt, iostat=ios) abs(v)
                    buf = adjustl(buf)
                    mant = buf(1:1)//buf(3:digits + 2)
                    read (buf(digits + 4:), '(i5)') e
                    digits = digits + 1
                end if
            end if
            write (ebuf, '(i0)') abs(e)
            ebuf = adjustl(ebuf)
            body = mant(1:1)//'.'//mant(2:digits)//'E'
            if (e < 0) then
                body = body//'-'
            else
                body = body//'+'
            end if
            body = body//repeat('0', max(0, ewidth - len_trim(ebuf)))//trim(ebuf)
            s = pad_left(sgn//body, total)
        end if
    end function ld_real

    function pad_left(t, w) result(s)
        character(*), intent(in) :: t
        integer, intent(in) :: w
        character(:), allocatable :: s
        s = repeat(' ', max(0, w - len(t)))//t
    end function pad_left

end module sf_listfmt
