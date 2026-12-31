! SPDX-License-Identifier: MIT
!> Formatted output: parsing format specifications and applying them.
!>
!> A format is parsed once, at compile time, into a flat list of edits with
!> group markers. At run time the list is walked as items arrive: control
!> edits (strings, X, T, /, P, SP, ...) are applied, and each item consumes the
!> next data edit, with repeat counts, nested groups and format reversion as
!> the standard describes.
!>
!> Input uses the same walk: each item takes the next data edit, which selects
!> a field of the current record; control edits move within the record or to
!> the next one. List-directed input is split into values by ld_next.
!>
!> Each numeric or logical item is converted by an internal WRITE of the host
!> compiler with that single edit descriptor (preceded by the current sign,
!> scale and rounding modes) and the item's own kind. Output therefore matches
!> compiled code exactly, including field overflow, rounding and exponents.
module sf_format
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit, input_unit, iostat_eor, iostat_end, int8, int16
    use sf_base
    use sf_std, only: std_level, option_name
    implicit none
    private
    public :: put_out, in_keep, in_forget, format_t, parse_format, data_edits_for, fmt_set_modes, ld_set_comma, &
              nml_find_group, nml_designator, nml_value_ahead, fmt_begin, fmt_int, fmt_real, fmt_real16, fmt_logical, fmt_string, fmt_end, &
              fmt_error, fmt_record, fmt_lens, fmt_nrec, fmt_push, fmt_pop, &
              in_begin, in_end, in_eof, fmt_in_begin, fmt_in_end, fmt_in_field, ld_begin, ld_next, &
              LD_VALUE, LD_NULL, LD_STOP, LD_EOF, ED_DATA, ED_GSTART, ED_GEND

    integer, parameter :: ED_DATA = 1, ED_STR = 2, ED_X = 3, ED_TL = 4, ED_TR = 5, ED_T = 6, &
                          ED_SLASH = 7, ED_COLON = 8, ED_SCALE = 9, ED_SIGN = 10, ED_ROUND = 11, &
                          ED_DECIMAL = 12, ED_GSTART = 13, ED_GEND = 14, ED_END = 15, ED_BLANK = 16, &
                          ED_LZ = 17

    type :: edit_t
        integer :: kind = 0
        !> Data edits: repeat count. Groups: repeat count (huge for "*").
        !> X, T, TL, TR, /: the count. P: the scale factor.
        integer :: n = 1
        !> Data edits: the class letter (I B O Z F E D G L A), the width
        !> (-1 when absent, as for A) and the descriptor text, such as F8.4.
        character :: letter = ' '
        integer :: w = -1
        character(:), allocatable :: text
        !> `ED_GEND`: index of the matching ED_GSTART.
        integer :: match = 0
    end type edit_t

    type :: format_t
        type(edit_t), allocatable :: e(:)
        integer :: ne = 0
        !> Where format reversion restarts, and whether there is any data edit.
        integer :: rev = 1
        logical :: has_data = .false.
        character(:), allocatable :: source
        !> Where the first comma is missing between two items, as in
        !> (F5.1 F5.1) (0 for none): gfortran's run-time error "Missing comma
        !> between descriptors" when the format is used. (None is needed
        !> after P, a string or a group's "(", or around / and :.)
        integer :: no_comma = 0
    end type format_t

    !> Set when an output operation fails; the caller reports it.
    character(:), allocatable :: fmt_error

    ! State of the formatted output statement being executed.
    type(format_t), pointer :: f => null()
    integer :: pos = 1, rep_left = 0, nstack = 0, item = 0
    integer :: gstart(64), gleft(64)
    character(:), allocatable :: rec
    integer :: rlen = 0, col = 0
    character(:), allocatable :: sign_mode, round_mode, decimal_mode
    !> LZS or LZP (F2023): the optional zero before the decimal symbol of
    !> F, E, D and G output left out or written; '' or LZ: as gfortran does.
    character(:), allocatable :: lz_mode
    !> BN or BZ: whether blanks in an input field are ignored or zeros.
    character(:), allocatable :: blank_mode
    integer :: scale = 0
    !> `Destination`: a unit, or capture of the records of an internal WRITE;
    !> whether the last record ends the line (ADVANCE='NO' leaves it open).
    integer :: dest_unit = 6
    logical :: capturing = .false., dest_advance = .true.
    !> The first error writing a record: the host's IOSTAT and message.
    integer, public :: out_ios = 0
    !> REPL queries: records on standard output lose their leading blanks.
    logical, public :: strip_output = .false.
    !> REPL timing runs after the first: standard output is discarded.
    logical, public :: discard_output = .false.
    character(:), allocatable, public :: out_msg
    !> The records an internal WRITE produced: fmt_nrec of them, one after
    !> another in fmt_record, record i of length fmt_lens(i).
    integer :: fmt_nrec = 0
    character(:), allocatable :: fmt_record
    integer, allocatable :: fmt_lens(:)

    !> Saved states, for an internal WRITE executed (by a function) while
    !> another output statement is in progress.
    type :: fmt_state_t
        type(format_t), pointer :: f => null()
        integer :: pos = 1, rep_left = 0, nstack = 0, item = 0, rlen = 0, col = 0, scale = 0
        integer :: dest_unit = 6, fmt_nrec = 0
        integer :: gstart(64), gleft(64)
        logical :: capturing = .false., dest_advance = .true.
        character(:), allocatable :: rec, sign_mode, round_mode, decimal_mode, lz_mode, fmt_record
        integer, allocatable :: fmt_lens(:)
    end type fmt_state_t
    type(fmt_state_t) :: saved(16)
    integer :: nsaved = 0

    !> Input. The current record is rec(1:rlen), read from col + 1. The source
    !> is standard input, or the records of an internal READ.
    logical :: inputting = .false., internal_source = .false., in_eof = .false.
    integer :: in_records = 0, in_unit = 5
    !> An internal READ from a CHARACTER array: the length of its elements,
    !> which follow one another in in_text (0: in_text is one record).
    integer :: in_reclen = 0
    !> A host error reading a record (other than the end of the file).
    integer, public :: in_ios = 0
    character(:), allocatable, public :: in_msg
    !> Non-advancing input: whether the statement is non-advancing, whether a
    !> field ran past the end of the record, and the characters transferred
    !> (SIZE=). The rest of the record of a non-advancing READ is kept for the
    !> next READ on its unit.
    logical, public :: in_noadv = .false., in_eor = .false.
    !> PAD='NO' (OPEN or READ): a field past the end of its record is the
    !> end-of-record condition, as in non-advancing input.
    logical, public :: in_pad_no = .false.
    !> DECIMAL='COMMA' in list-directed input: values separated by ';', with
    !> ',' their decimal symbol.
    character :: ld_sep = ','
    integer, public :: in_size = 0
    type :: pending_t
        integer :: unit = 0, col = 0
        character(:), allocatable :: text
    end type pending_t
    type(pending_t) :: pending(64)
    integer :: npending = 0
    !> Units whose end of file has been read: reading again is an error.
    integer :: eof_units(64)
    integer :: neof = 0
    character(:), allocatable :: in_text
    !> List-directed input: a repeat count in progress, and whether a "/" ended
    !> the input or a value was just read (so that a comma is a separator).
    integer, parameter :: LD_VALUE = 0, LD_NULL = 1, LD_STOP = 2, LD_EOF = 3
    integer :: ld_rep = 0, ld_rep_status = 0
    character(:), allocatable :: ld_rep_tok
    logical :: ld_rep_quoted = .false., ld_stopped = .false., ld_after_value = .false.

contains

    ! ------------------------------------------------------------ input
    !> Start a READ from standard input, or from text (an internal READ). The
    !> first record is read now, as each READ statement starts a new record.
    subroutine in_begin(internal, text, unit, reclen)
        logical, intent(in) :: internal
        character(*), intent(in) :: text
        integer, intent(in), optional :: unit
        !> An internal READ from an array: the length of its elements.
        integer, intent(in), optional :: reclen
        inputting = .true.
        in_unit = 5
        if (present(unit)) in_unit = unit
        in_ios = 0
        in_msg = ''
        internal_source = internal
        in_text = text
        in_reclen = 0
        if (present(reclen)) in_reclen = reclen
        in_records = 0
        in_eof = .false.
        in_eor = .false.
        in_size = 0
        fmt_error = ''
        if (.not. allocated(rec)) allocate (character(256) :: rec)
        if (.not. internal) then
            if (any(eof_units(1:neof) == in_unit)) then
                in_eof = .true.
                in_ios = 5001
                in_msg = 'Sequential READ or WRITE not allowed after EOF marker, possibly use REWIND or BACKSPACE'
                return
            end if
            if (resume_pending()) return
        end if
        call next_record()
    contains
        logical function resume_pending()
            integer :: i
            resume_pending = .false.
            do i = 1, npending
                if (pending(i)%unit == in_unit) then
                    call put_record(pending(i)%text)
                    col = pending(i)%col
                    in_records = 1
                    pending(i) = pending(npending)
                    npending = npending - 1
                    resume_pending = .true.
                    return
                end if
            end do
        end function resume_pending
    end subroutine in_begin

    !> At the end of a non-advancing READ: keep the rest of the record.
    subroutine in_keep()
        if (npending == size(pending)) return
        npending = npending + 1
        pending(npending)%unit = in_unit
        pending(npending)%text = rec(1:rlen)
        pending(npending)%col = col
    end subroutine in_keep

    !> After OPEN, CLOSE, REWIND, BACKSPACE or ENDFILE: forget the kept record
    !> and the end of file of a unit.
    subroutine in_forget(unit)
        integer, intent(in) :: unit
        integer :: i
        do i = npending, 1, -1
            if (pending(i)%unit == unit) then
                pending(i) = pending(npending)
                npending = npending - 1
            end if
        end do
        do i = neof, 1, -1
            if (eof_units(i) == unit) then
                eof_units(i) = eof_units(neof)
                neof = neof - 1
            end if
        end do
    end subroutine in_forget

    subroutine in_end()
        inputting = .false.
    end subroutine in_end

    !> Advance the input to its next record: the next line of the internal
    !> CHARACTER source or of the unit, or end of file.
    subroutine next_record()
        character(len=4096) :: buf
        character(len=512) :: msg
        character(:), allocatable :: line
        integer :: ios, sz
        col = 0
        rlen = 0
        if (in_eof) return
        if (internal_source) then
            if (in_reclen > 0) then
                if (in_records*in_reclen >= len(in_text)) then
                    in_eof = .true.
                    return
                end if
                line = in_text(in_records*in_reclen + 1:(in_records + 1)*in_reclen)
            else if (in_records > 0) then
                in_eof = .true.
                return
            else
                line = in_text
            end if
        else
            line = ''
            do
                read (in_unit, '(a)', advance='no', size=sz, iostat=ios, iomsg=msg) buf
                line = line//buf(1:sz)
                if (ios == iostat_eor) exit
                if (ios == iostat_end) then
                    if (len(line) == 0) then
                        in_eof = .true.
                        if (neof < size(eof_units) .and. .not. any(eof_units(1:neof) == in_unit)) then
                            neof = neof + 1
                            eof_units(neof) = in_unit
                        end if
                        return
                    end if
                    exit
                end if
                if (ios /= 0) then
                    in_eof = .true.
                    in_ios = ios
                    in_msg = trim(msg)
                    return
                end if
            end do
            if (len(line) > 0) then
                if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
            end if
        end if
        in_records = in_records + 1
        call put_record(line)
    end subroutine next_record

    subroutine put_record(line)
        character(*), intent(in) :: line
        if (len(rec) < len(line)) then
            deallocate (rec)
            allocate (character(2*len(line)) :: rec)
        end if
        rec(1:len(line)) = line
        rlen = len(line)
        col = 0
    end subroutine put_record

    subroutine fmt_in_begin(fmt)
        type(format_t), target, intent(in) :: fmt
        f => fmt
        blank_mode = ''
        pos = 1
        rep_left = 0
        nstack = 0
        item = 0
        sign_mode = ''
        round_mode = ''
        decimal_mode = ''
        lz_mode = ''
        scale = 0
    end subroutine fmt_in_begin

    !> At the end of the input list: the control edits up to the next data
    !> edit, a colon or the end of the format, as '/' in "(15x,12a5/)",
    !> which skips a record.
    subroutine fmt_in_end()
        if (.not. associated(f)) return
        do
            if (pos > size(f%e)) exit
            select case (f%e(pos)%kind)
            case (ED_DATA, ED_END, ED_COLON)
                exit
            case (ED_GSTART)
                nstack = nstack + 1
                gstart(nstack) = pos
                gleft(nstack) = f%e(pos)%n
                pos = pos + 1
            case (ED_GEND)
                gleft(nstack) = gleft(nstack) - 1
                if (gleft(nstack) > 0) then
                    pos = gstart(nstack) + 1
                else
                    nstack = nstack - 1
                    pos = pos + 1
                end if
            case default
                call control(f%e(pos))
                pos = pos + 1
            end select
            if (in_eof) exit
        end do
        f => null()
    end subroutine fmt_in_end

    !> The field for the next input item, whose type is what ('I' INTEGER, 'R'
    !> REAL, 'L' LOGICAL, 'C' CHARACTER of length clen), and the host format
    !> to convert it with. Errors go to fmt_error.
    subroutine fmt_in_field(what, clen, field, hfmt)
        character, intent(in) :: what
        integer, intent(in) :: clen
        character(:), allocatable, intent(out) :: field, hfmt
        integer :: at, w
        field = ''
        hfmt = ''
        at = next_data()
        if (at == 0) return
        select case (what)
        case ('I'); if (index('IBOZG', f%e(at)%letter) == 0) call input_type_error('INTEGER')
        case ('R'); if (index('FEDG', f%e(at)%letter) == 0) call input_type_error('REAL')
        case ('L'); if (index('LG', f%e(at)%letter) == 0) call input_type_error('LOGICAL')
        case default; if (index('AG', f%e(at)%letter) == 0) call input_type_error('CHARACTER')
        end select
        if (len(fmt_error) > 0) return
        w = f%e(at)%w
        if (w < 0) w = clen
        if (w == 0 .or. f%e(at)%text == 'AT') then
            fmt_error = 'the edit descriptor '//f%e(at)%text//' cannot be used for input'
            return
        end if
        ! A record shorter than the field is padded with blanks; in
        ! non-advancing input this is the end-of-record condition.
        if (col >= rlen) then
            field = repeat(' ', w)
        else
            field = rec(col + 1:min(col + w, rlen))//repeat(' ', max(col + w - rlen, 0))
        end if
        in_size = in_size + max(0, min(w, rlen - col))
        if ((in_noadv .or. in_pad_no) .and. col + w > rlen) in_eor = .true.
        col = col + w
        hfmt = host_format(f%e(at))
        if (f%e(at)%letter == 'A' .and. f%e(at)%w < 0) hfmt = '(A'//int_text(w)//')'
    contains
        subroutine input_type_error(kind)
            character(*), intent(in) :: kind
            fmt_error = 'the format gives '//f%e(at)%text//' for input item '//int_text(item)//', which is '//kind
        end subroutine input_type_error
    end subroutine fmt_in_field

    !> The modes a statement starts with (from its specifiers, or its unit's
    !> connection), as edit descriptors: SP, RD, DC, BZ, LZS and the like, or ''.
    subroutine fmt_set_modes(sgn, rnd, dec, blk, lz)
        character(*), intent(in) :: sgn, rnd, dec, blk, lz
        sign_mode = sgn
        round_mode = rnd
        decimal_mode = dec
        blank_mode = blk
        lz_mode = lz
    end subroutine fmt_set_modes

    subroutine ld_set_comma(comma)
        logical, intent(in) :: comma
        ld_sep = merge(';', ',', comma)
    end subroutine ld_set_comma

    ! ------------------------------------------------------------ NAMELIST input
    !> Skip to the start of group name, "&name" (or "$name") as the first
    !> nonblank of a record; found is false at the end of the input.
    subroutine nml_find_group(name, found)
        character(*), intent(in) :: name
        logical, intent(out) :: found
        integer :: j, k
        found = .false.
        do
            if (in_eof) return
            k = col
            do while (k < rlen)
                if (rec(k + 1:k + 1) /= ' ' .and. rec(k + 1:k + 1) /= achar(9)) exit
                k = k + 1
            end do
            if (k < rlen) then
                if (rec(k + 1:k + 1) == '&' .or. rec(k + 1:k + 1) == '$') then
                    j = k + 2
                    do while (j <= rlen)
                        if (.not. name_char(rec(j:j))) exit
                        j = j + 1
                    end do
                    if (lower_text(rec(k + 2:j - 1)) == lower_text(name)) then
                        col = j - 1
                        call ld_begin()
                        found = .true.
                        return
                    end if
                end if
            end if
            call next_record()
        end do
    end subroutine nml_find_group

    !> The next object designator, as "v(2:3)" or "p%r(1)" (lower case, no
    !> blanks), up to and past its "=": status 1; 0 at the group's end ("/"
    !> or "&end"); -1 at the end of the input; -2 for text that is not a
    !> designator.
    subroutine nml_designator(text, status)
        character(:), allocatable, intent(out) :: text
        integer, intent(out) :: status
        character :: c
        text = ''
        status = -1
        do
            if (in_eof) return
            do while (col < rlen)
                c = rec(col + 1:col + 1)
                if (c /= ' ' .and. c /= achar(9) .and. c /= ld_sep) exit
                col = col + 1
            end do
            if (col >= rlen) then
                call next_record()
                cycle
            end if
            c = rec(col + 1:col + 1)
            if (c == '!') then
                col = rlen
                cycle
            end if
            exit
        end do
        if (c == '/' .or. c == '&' .or. c == '$') then
            col = col + 1
            status = 0
            return
        end if
        do while (col < rlen)
            c = rec(col + 1:col + 1)
            col = col + 1
            if (c == '=') then
                status = 1
                text = lower_text(text)
                ld_rep = 0
                ld_after_value = .false.
                return
            end if
            if (c /= ' ' .and. c /= achar(9)) text = text//c
        end do
        status = -2
    end subroutine nml_designator

    !> Whether a value comes next for the current object (not another
    !> object's "name =", or the group's end); a separator after a value is
    !> passed over, comments and the ends of records too.
    logical function nml_value_ahead() result(yes)
        character :: c
        integer :: j, depth
        yes = .true.
        if (ld_rep > 0) return
        do
            if (in_eof) then
                yes = .false.
                return
            end if
            do while (col < rlen)
                if (rec(col + 1:col + 1) /= ' ' .and. rec(col + 1:col + 1) /= achar(9)) exit
                col = col + 1
            end do
            if (col >= rlen) then
                call next_record()
                ld_after_value = .false.
                cycle
            end if
            c = rec(col + 1:col + 1)
            if (c == '!') then
                col = rlen
                cycle
            end if
            if (c == ld_sep .and. ld_after_value) then
                col = col + 1
                ld_after_value = .false.
                cycle
            end if
            exit
        end do
        if (c == '/' .or. c == '&' .or. c == '$') then
            yes = .false.
            return
        end if
        if (.not. (lower_text(c) >= 'a' .and. lower_text(c) <= 'z')) return
        ! A name, then subscripts and components, then "=": the next object.
        j = col + 1
        call skip_name()
        do
            call skip_blanks_at()
            if (j > rlen) exit
            if (rec(j:j) == '(') then
                depth = 0
                do while (j <= rlen)
                    if (rec(j:j) == '(') depth = depth + 1
                    if (rec(j:j) == ')') depth = depth - 1
                    j = j + 1
                    if (depth == 0) exit
                end do
            else if (rec(j:j) == '%') then
                j = j + 1
                call skip_blanks_at()
                call skip_name()
            else
                exit
            end if
        end do
        if (j <= rlen) then
            if (rec(j:j) == '=') yes = .false.
        end if
    contains
        subroutine skip_name()
            do while (j <= rlen)
                if (.not. name_char(rec(j:j))) exit
                j = j + 1
            end do
        end subroutine skip_name

        subroutine skip_blanks_at()
            do while (j <= rlen)
                if (rec(j:j) /= ' ' .and. rec(j:j) /= achar(9)) exit
                j = j + 1
            end do
        end subroutine skip_blanks_at
    end function nml_value_ahead

    logical function name_char(c)
        character, intent(in) :: c
        name_char = index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_', c) > 0
    end function name_char

    function lower_text(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: q
        r = s
        do q = 1, len(s)
            if (s(q:q) >= 'A' .and. s(q:q) <= 'Z') r(q:q) = achar(iachar(s(q:q)) + 32)
        end do
    end function lower_text

    subroutine ld_begin()
        ld_rep = 0
        ld_stopped = .false.
        ld_after_value = .false.
    end subroutine ld_begin

    !> The next list-directed value: status LD_VALUE with its text in tok
    !> (quoted tells whether it was a quoted string), LD_NULL for a null value,
    !> LD_STOP after "/", or LD_EOF at the end of the input.
    subroutine ld_next(tok, quoted, status)
        character(:), allocatable, intent(out) :: tok
        logical, intent(out) :: quoted
        integer, intent(out) :: status
        character :: c
        integer :: start, k, r
        tok = ''
        quoted = .false.
        if (ld_stopped) then
            status = LD_STOP
            return
        end if
        if (ld_rep > 0) then
            ld_rep = ld_rep - 1
            status = ld_rep_status
            tok = ld_rep_tok
            quoted = ld_rep_quoted
            return
        end if
        do
            ! Skip blanks; the end of a record is a separator too.
            do while (col < rlen)
                if (rec(col + 1:col + 1) /= ' ' .and. rec(col + 1:col + 1) /= achar(9)) exit
                col = col + 1
            end do
            if (col >= rlen) then
                call next_record()
                if (in_eof) then
                    status = LD_EOF
                    return
                end if
                ld_after_value = .false.
                cycle
            end if
            c = rec(col + 1:col + 1)
            if (c == ld_sep) then
                col = col + 1
                if (ld_after_value) then
                    ld_after_value = .false.
                    cycle
                end if
                status = LD_NULL
                return
            end if
            if (c == '/') then
                ld_stopped = .true.
                status = LD_STOP
                return
            end if
            exit
        end do
        ! A repeat count r* before a value or a null value.
        start = col + 1
        k = start
        do while (k <= rlen)
            if (index('0123456789', rec(k:k)) == 0) exit
            k = k + 1
        end do
        r = 0
        if (k > start .and. k <= rlen) then
            if (rec(k:k) == '*') then
                read (rec(start:k - 1), *) r
                col = k
            end if
        end if
        call read_value(tok, quoted, status)
        ld_after_value = .true.
        if (r > 1) then
            ld_rep = r - 1
            ld_rep_status = status
            ld_rep_tok = tok
            ld_rep_quoted = quoted
        end if
    end subroutine ld_next

    !> A value at col: a quoted string, or text up to a separator. After r*, a
    !> separator right away is a null value.
    subroutine read_value(tok, quoted, status)
        character(:), allocatable, intent(out) :: tok
        logical, intent(out) :: quoted
        integer, intent(out) :: status
        character :: q
        status = LD_VALUE
        quoted = .false.
        tok = ''
        if (col >= rlen) then
            status = LD_NULL
            return
        end if
        q = rec(col + 1:col + 1)
        if (q == '''' .or. q == '"') then
            quoted = .true.
            col = col + 1
            do
                if (col >= rlen) then
                    ! A string may continue on the next record.
                    call next_record()
                    if (in_eof) return
                    cycle
                end if
                if (rec(col + 1:col + 1) == q) then
                    if (col + 2 <= rlen) then
                        if (rec(col + 2:col + 2) == q) then
                            tok = tok//q
                            col = col + 2
                            cycle
                        end if
                    end if
                    col = col + 1
                    exit
                end if
                tok = tok//rec(col + 1:col + 1)
                col = col + 1
            end do
            return
        end if
        if (q == ' ' .or. q == ld_sep .or. q == '/') then
            status = LD_NULL
            return
        end if
        if (q == '(') then
            ! A COMPLEX value, which may continue on the next record.
            do
                if (col >= rlen) then
                    call next_record()
                    if (in_eof) return
                    tok = tok//' '
                    cycle
                end if
                q = rec(col + 1:col + 1)
                tok = tok//q
                col = col + 1
                if (q == ')') exit
            end do
            call comma_decimal()
            return
        end if
        do while (col < rlen)
            q = rec(col + 1:col + 1)
            if (q == ' ' .or. q == ld_sep .or. q == '/' .or. q == achar(9)) exit
            tok = tok//q
            col = col + 1
        end do
        call comma_decimal()
    contains
        !> (DECIMAL='COMMA': the value as with a decimal point, ';' as ',').
        subroutine comma_decimal()
            integer :: j
            if (ld_sep /= ';') return
            do j = 1, len(tok)
                if (tok(j:j) == ',') then
                    tok(j:j) = '.'
                else if (tok(j:j) == ';') then
                    tok(j:j) = ','
                end if
            end do
        end subroutine comma_decimal
    end subroutine read_value

    subroutine fmt_push()
        if (nsaved == size(saved)) then
            fmt_error = 'output statements are nested too deeply'
            return
        end if
        nsaved = nsaved + 1
        saved(nsaved)%f => f
        saved(nsaved)%pos = pos; saved(nsaved)%rep_left = rep_left; saved(nsaved)%nstack = nstack
        saved(nsaved)%item = item; saved(nsaved)%rlen = rlen; saved(nsaved)%col = col
        saved(nsaved)%scale = scale; saved(nsaved)%dest_unit = dest_unit; saved(nsaved)%fmt_nrec = fmt_nrec
        saved(nsaved)%dest_advance = dest_advance
        saved(nsaved)%gstart = gstart; saved(nsaved)%gleft = gleft; saved(nsaved)%capturing = capturing
        saved(nsaved)%rec = ''
        if (allocated(rec)) saved(nsaved)%rec = rec(1:rlen)
        saved(nsaved)%sign_mode = ''
        saved(nsaved)%round_mode = ''
        saved(nsaved)%decimal_mode = ''
        if (allocated(sign_mode)) saved(nsaved)%sign_mode = sign_mode
        if (allocated(round_mode)) saved(nsaved)%round_mode = round_mode
        if (allocated(decimal_mode)) saved(nsaved)%decimal_mode = decimal_mode
        saved(nsaved)%lz_mode = ''
        if (allocated(lz_mode)) saved(nsaved)%lz_mode = lz_mode
        saved(nsaved)%fmt_record = ''
        if (allocated(fmt_record)) saved(nsaved)%fmt_record = fmt_record
        if (allocated(fmt_lens)) saved(nsaved)%fmt_lens = fmt_lens
    end subroutine fmt_push

    subroutine fmt_pop()
        f => saved(nsaved)%f
        pos = saved(nsaved)%pos; rep_left = saved(nsaved)%rep_left; nstack = saved(nsaved)%nstack
        item = saved(nsaved)%item; rlen = saved(nsaved)%rlen; col = saved(nsaved)%col
        scale = saved(nsaved)%scale; dest_unit = saved(nsaved)%dest_unit; fmt_nrec = saved(nsaved)%fmt_nrec
        dest_advance = saved(nsaved)%dest_advance
        gstart = saved(nsaved)%gstart; gleft = saved(nsaved)%gleft; capturing = saved(nsaved)%capturing
        if (len(rec) < rlen) then
            deallocate (rec)
            allocate (character(2*rlen) :: rec)
        end if
        rec(1:rlen) = saved(nsaved)%rec
        sign_mode = saved(nsaved)%sign_mode
        round_mode = saved(nsaved)%round_mode
        decimal_mode = saved(nsaved)%decimal_mode
        lz_mode = saved(nsaved)%lz_mode
        fmt_record = saved(nsaved)%fmt_record
        if (allocated(saved(nsaved)%fmt_lens)) fmt_lens = saved(nsaved)%fmt_lens
        nsaved = nsaved - 1
    end subroutine fmt_pop

    ! ------------------------------------------------------------ parsing
    !> The data edit descriptor (its text, as AT or F8.3) that each of n
    !> output items meets with format fmt, reversion included; ok is false if
    !> the format has no data edit.
    subroutine data_edits_for(fmt, n, texts, ok)
        type(format_t), intent(in) :: fmt
        integer, intent(in) :: n
        character(len=32), intent(out) :: texts(n)
        logical, intent(out) :: ok
        integer :: got, before
        texts = ''
        got = 0
        ok = .false.
        if (n == 0) then
            ok = .true.
            return
        end if
        call walk(1, fmt%ne)
        do while (got < n)
            before = got
            call walk(fmt%rev, fmt%ne)
            if (got == before) return
        end do
        ok = .true.
    contains
        !> For data_edits_for: the format items a to b, nested groups included,
        !> noting the data edit descriptor each output item meets.
        recursive subroutine walk(a, b)
            integer, intent(in) :: a, b
            integer :: j, r, last, k, before2
            j = a
            do while (j <= b .and. got < n)
                select case (fmt%e(j)%kind)
                case (ED_DATA)
                    do r = 1, fmt%e(j)%n
                        if (got == n) exit
                        got = got + 1
                        texts(got) = fmt%e(j)%text
                    end do
                    j = j + 1
                case (ED_GSTART)
                    last = j
                    do k = j + 1, fmt%ne
                        if (fmt%e(k)%kind == ED_GEND .and. fmt%e(k)%match == j) then
                            last = k
                            exit
                        end if
                    end do
                    r = 0
                    do while (r < fmt%e(j)%n .and. got < n)
                        before2 = got
                        call walk(j + 1, last - 1)
                        if (got == before2) exit
                        r = r + 1
                    end do
                    j = last + 1
                case default
                    j = j + 1
                end select
            end do
        end subroutine walk
    end subroutine data_edits_for

    !> Parse format specification text, such as "(2F8.4, ' x', I0)", into
    !> fmt: its edit descriptors in order, with repeat counts and nested
    !> groups. On an error, msg says what is wrong and at is the 1-based
    !> position in text; msg is '' if it parsed.
    subroutine parse_format(text, fmt, msg, at)
        character(*), intent(in) :: text
        type(format_t), intent(out) :: fmt
        character(:), allocatable, intent(out) :: msg
        integer, intent(out) :: at
        integer :: i, depth, open_at(64), last_top
        logical :: need_comma, saw_comma
        msg = ''
        at = 0
        fmt%source = text
        allocate (fmt%e(16))
        fmt%ne = 0
        i = 1
        call skip_blanks()
        if (i > len(text)) then
            call fail_at('a format must be enclosed in parentheses')
            return
        end if
        if (text(i:i) /= '(') then
            call fail_at('a format must start with "("')
            return
        end if
        i = i + 1
        depth = 0
        last_top = 0
        need_comma = .false.
        do
            saw_comma = .false.
            call skip_separators()
            if (i > len(text)) then
                call fail_at('the format has no closing ")"')
                return
            end if
            if (text(i:i) == ')') then
                if (depth == 0) then
                    i = i + 1
                    exit
                end if
                call add(ED_GEND)
                fmt%e(fmt%ne)%match = open_at(depth)
                depth = depth - 1
                i = i + 1
                need_comma = .true.
                cycle
            end if
            if (need_comma .and. .not. saw_comma .and. text(i:i) /= '/' .and. text(i:i) /= ':' .and. &
                fmt%no_comma == 0) fmt%no_comma = i
            call parse_item()
            if (len(msg) > 0) return
            select case (fmt%e(fmt%ne)%kind)
            case (ED_SCALE, ED_STR, ED_SLASH, ED_COLON, ED_GSTART)
                need_comma = .false.
            case default
                need_comma = .true.
            end select
        end do
        call skip_blanks()
        if (i <= len(text)) then
            call fail_at('unexpected text after the closing ")" of the format')
            return
        end if
        call add(ED_END)
        fmt%rev = 1
        if (last_top > 0) fmt%rev = last_top
    contains
        !> One item of the format at position i: a data edit descriptor with its
        !> repeat count, a nested group, a string, or a control edit descriptor
        !> (/, :, X, T, P, S, B, R, D, H), appended to fmt.
        subroutine parse_item()
            integer :: r, k, start
            logical :: have_r, negative
            character :: c
            start = i
            have_r = .false.
            negative = .false.
            r = 1
            c = text(i:i)
            if (c == '+' .or. c == '-') then
                negative = c == '-'
                i = i + 1
                call skip_blanks()
                if (.not. is_digit()) then
                    call fail_at('expected a number after the sign')
                    return
                end if
            end if
            if (is_digit()) then
                r = read_int()
                have_r = .true.
                call skip_blanks()
                if (i > len(text)) then
                    call fail_at('unexpected end of the format')
                    return
                end if
            end if
            if (negative) r = -r
            c = upper_char(text(i:i))
            if (c == 'P') then
                if (.not. have_r) then
                    call fail_at('P needs a scale factor before it, as in 1P')
                    return
                end if
                call add(ED_SCALE)
                fmt%e(fmt%ne)%n = r
                i = i + 1
                return
            end if
            if (negative .or. (c == '+')) then
                call fail_at('only a scale factor (as in -1P) can have a sign')
                return
            end if
            if (have_r .and. r == 0 .and. c /= 'X') then
                call fail_at('a repeat count must be positive')
                return
            end if
            select case (c)
            case ('(')
                call add(ED_GSTART)
                fmt%e(fmt%ne)%n = r
                if (depth == 0) last_top = fmt%ne
                depth = depth + 1
                if (depth > size(open_at)) then
                    call fail_at('format groups are nested too deeply')
                    return
                end if
                open_at(depth) = fmt%ne
                i = i + 1
            case ('*')
                if (have_r) then
                    call fail_at('unexpected "*"')
                    return
                end if
                i = i + 1
                call skip_blanks()
                if (i > len(text)) then
                    call fail_at('"*" must be followed by a group, as in *(I0, 1X)')
                    return
                end if
                if (text(i:i) /= '(') then
                    call fail_at('"*" must be followed by a group, as in *(I0, 1X)')
                    return
                end if
                call add(ED_GSTART)
                fmt%e(fmt%ne)%n = huge(1)
                if (depth == 0) last_top = fmt%ne
                depth = depth + 1
                open_at(depth) = fmt%ne
                i = i + 1
            case ('''', '"')
                if (have_r) then
                    call fail_at('a character string in a format cannot have a repeat count')
                    return
                end if
                call parse_string()
            case ('/')
                call add(ED_SLASH)
                fmt%e(fmt%ne)%n = r
                i = i + 1
            case (':')
                if (have_r) then
                    call fail_at('":" cannot have a repeat count')
                    return
                end if
                call add(ED_COLON)
                i = i + 1
            case ('X')
                call add(ED_X)
                fmt%e(fmt%ne)%n = r
                i = i + 1
            case ('H')
                ! Hollerith, nHtext (deleted in F77, as gfortran accepts it):
                ! the next n characters, blanks too, are written as a string.
                if (.not. have_r) then
                    call fail_at('H needs a count of characters, as in 5Hhello')
                    return
                end if
                if (i + r > len(text)) then
                    call fail_at('the Hollerith (nH) text runs past the end of the format')
                    return
                end if
                call add(ED_STR)
                fmt%e(fmt%ne)%text = text(i + 1:i + r)
                i = i + r + 1
            case ('T')
                if (have_r) then
                    call fail_at('T cannot have a repeat count')
                    return
                end if
                i = i + 1
                k = ED_T
                if (i <= len(text)) then
                    if (upper_char(text(i:i)) == 'L') then
                        k = ED_TL
                        i = i + 1
                    else if (upper_char(text(i:i)) == 'R') then
                        k = ED_TR
                        i = i + 1
                    end if
                end if
                call skip_blanks()
                if (.not. is_digit()) then
                    call fail_at('T, TL and TR need a position, as in T10')
                    return
                end if
                call add(k)
                fmt%e(fmt%ne)%n = read_int()
                if (k == ED_T .and. fmt%e(fmt%ne)%n < 1) then
                    call fail_at('the position of T must be at least 1')
                    return
                end if
            case default
                if (have_r .or. .not. mode_edit()) call parse_data(r, start)
            end select
        end subroutine parse_item

        !> S, SP, SS, BN, BZ, RU, RD, RZ, RN, RC, RP, DC, DP. Returns .false. if
        !> the text at i is not one of them.
        logical function mode_edit() result(ok)
            character(2) :: two
            ok = .true.
            two = '  '
            if (i + 1 <= len(text)) two = upper_char(text(i:i))//upper_char(text(i + 1:i + 1))
            if (two == 'LZ') then
                ! LZ, LZS, LZP (F2023).
                call add(ED_LZ)
                fmt%e(fmt%ne)%text = 'LZ'
                i = i + 2
                if (i <= len(text)) then
                    if (upper_char(text(i:i)) == 'S' .or. upper_char(text(i:i)) == 'P') then
                        fmt%e(fmt%ne)%text = 'LZ'//upper_char(text(i:i))
                        i = i + 1
                    end if
                end if
                return
            end if
            select case (two)
            case ('SP', 'SS')
                call add(ED_SIGN)
                fmt%e(fmt%ne)%text = two
                i = i + 2
            case ('BN', 'BZ')
                call add(ED_BLANK)
                fmt%e(fmt%ne)%text = two
                i = i + 2
            case ('RU', 'RD', 'RZ', 'RN', 'RC', 'RP')
                call add(ED_ROUND)
                fmt%e(fmt%ne)%text = two
                i = i + 2
            case ('DC', 'DP')
                call add(ED_DECIMAL)
                fmt%e(fmt%ne)%text = two
                i = i + 2
            case default
                if (upper_char(text(i:i)) == 'S') then
                    call add(ED_SIGN)
                    fmt%e(fmt%ne)%text = 'S'
                    i = i + 1
                else
                    ok = .false.
                end if
            end select
        end function mode_edit

        !> A data edit descriptor with repeat count r.
        subroutine parse_data(r, start)
            integer, intent(in) :: r, start
            character :: c
            character(:), allocatable :: name, spec
            integer :: w, d, e
            c = upper_char(text(i:i))
            name = c
            i = i + 1
            if (c == 'E' .and. i <= len(text)) then
                if (upper_char(text(i:i)) == 'N' .or. upper_char(text(i:i)) == 'S') then
                    name = 'E'//upper_char(text(i:i))
                    i = i + 1
                end if
            end if
            if (c == 'A' .and. i <= len(text)) then
                ! AT (F2023): the value without trailing blanks; no width.
                if (upper_char(text(i:i)) == 'T') then
                    name = 'AT'
                    i = i + 1
                    call skip_blanks()
                    if (is_digit()) then
                        call fail_at('AT cannot have a width')
                        return
                    end if
                end if
            end if
            select case (c)
            case ('I', 'B', 'O', 'Z', 'F', 'E', 'D', 'G', 'L', 'A')
            case default
                i = start
                call fail_at('unknown edit descriptor "'//text(start:min(start, len(text)))//'"')
                return
            end select
            w = -1
            d = -1
            e = -1
            call skip_blanks()
            if (is_digit()) w = read_int()
            ! (L without a width is L1, as gfortran takes it.)
            if (w < 0 .and. c == 'L') w = 1
            if (w < 0 .and. c /= 'A') then
                call fail_at(name//' needs a width, as in '//name//trim(merge('8.3', '10 ', &
                             index('FEDG', c) > 0)))
                return
            end if
            if (i <= len(text)) then
                if (text(i:i) == '.') then
                    i = i + 1
                    call skip_blanks()
                    if (.not. is_digit()) then
                        call fail_at('expected a number after "."')
                        return
                    end if
                    d = read_int()
                end if
            end if
            if (i <= len(text) .and. (c == 'E' .or. c == 'G') .and. d >= 0) then
                if (upper_char(text(i:i)) == 'E') then
                    i = i + 1
                    call skip_blanks()
                    if (.not. is_digit()) then
                        call fail_at('expected an exponent width after "E"')
                        return
                    end if
                    e = read_int()
                end if
            end if
            select case (c)
            case ('F', 'E', 'D')
                if (d < 0) then
                    call fail_at(name//int_text(w)//' needs a number of digits, as in '//name//int_text(w)//'.3')
                    return
                end if
                if (w == 0 .and. c /= 'F') then
                    call fail_at('the width of '//name//' cannot be zero')
                    return
                end if
            case ('L', 'A')
                if (d >= 0) then
                    call fail_at(name//' cannot have digits after "."')
                    return
                end if
                if (c == 'L' .and. w == 0) then
                    call fail_at('the width of L cannot be zero')
                    return
                end if
            end select
            spec = name
            if (w >= 0) spec = spec//int_text(w)
            if (d >= 0) spec = spec//'.'//int_text(d)
            if (e >= 0) spec = spec//'E'//int_text(e)
            call add(ED_DATA)
            fmt%e(fmt%ne)%n = r
            fmt%e(fmt%ne)%letter = c
            fmt%e(fmt%ne)%w = w
            fmt%e(fmt%ne)%text = spec
            fmt%has_data = .true.
        end subroutine parse_data

        subroutine parse_string()
            character :: q
            character(:), allocatable :: s
            q = text(i:i)
            i = i + 1
            s = ''
            do
                if (i > len(text)) then
                    call fail_at('unterminated character string in the format')
                    return
                end if
                if (text(i:i) == q) then
                    if (i < len(text)) then
                        if (text(i + 1:i + 1) == q) then
                            s = s//q
                            i = i + 2
                            cycle
                        end if
                    end if
                    i = i + 1
                    exit
                end if
                s = s//text(i:i)
                i = i + 1
            end do
            call add(ED_STR)
            fmt%e(fmt%ne)%text = s
        end subroutine parse_string

        subroutine add(kind)
            integer, intent(in) :: kind
            type(edit_t), allocatable :: tmp(:)
            if (fmt%ne == size(fmt%e)) then
                allocate (tmp(2*size(fmt%e)))
                tmp(1:fmt%ne) = fmt%e(1:fmt%ne)
                call move_alloc(tmp, fmt%e)
            end if
            fmt%ne = fmt%ne + 1
            fmt%e(fmt%ne)%kind = kind
            fmt%e(fmt%ne)%text = ''
        end subroutine add

        logical function is_digit()
            is_digit = .false.
            if (i <= len(text)) is_digit = index('0123456789', text(i:i)) > 0
        end function is_digit

        integer function read_int() result(v)
            v = 0
            do while (is_digit())
                if (v > 100000000) then
                    call fail_at('number too large in the format')
                    return
                end if
                v = 10*v + (iachar(text(i:i)) - iachar('0'))
                i = i + 1
                ! Blanks are insignificant inside a format, even within numbers.
                call skip_blanks()
            end do
        end function read_int

        subroutine skip_blanks()
            do while (i <= len(text))
                if (text(i:i) /= ' ') exit
                i = i + 1
            end do
        end subroutine skip_blanks

        subroutine skip_separators()
            do while (i <= len(text))
                if (text(i:i) /= ' ' .and. text(i:i) /= ',') exit
                if (text(i:i) == ',') saw_comma = .true.
                i = i + 1
            end do
        end subroutine skip_separators

        subroutine fail_at(m)
            character(*), intent(in) :: m
            if (len(msg) > 0) return
            msg = m
            at = i
        end subroutine fail_at
    end subroutine parse_format

    character function upper_char(c)
        character, intent(in) :: c
        upper_char = c
        if (c >= 'a' .and. c <= 'z') upper_char = achar(iachar(c) - 32)
    end function upper_char

    function int_text(v) result(s)
        integer, intent(in) :: v
        character(:), allocatable :: s
        s = int_str(int(v, kind=i8))
    end function int_text

    ! ------------------------------------------------------------ execution
    subroutine fmt_begin(fmt, unit, capture, advance)
        type(format_t), target, intent(in) :: fmt
        integer, intent(in), optional :: unit
        logical, intent(in), optional :: capture, advance
        f => fmt
        dest_advance = .true.
        if (present(advance)) dest_advance = advance
        inputting = .false.
        blank_mode = ''
        dest_unit = 6
        if (present(unit)) dest_unit = unit
        capturing = .false.
        if (present(capture)) capturing = capture
        fmt_nrec = 0
        fmt_record = ''
        pos = 1
        rep_left = 0
        nstack = 0
        item = 0
        rlen = 0
        col = 0
        if (.not. allocated(rec)) allocate (character(256) :: rec)
        sign_mode = ''
        round_mode = ''
        decimal_mode = ''
        lz_mode = ''
        scale = 0
        fmt_error = ''
    end subroutine fmt_begin

    !> Advance to the next data edit, applying control edits on the way, and
    !> return its index (0 on error).
    integer function next_data() result(at)
        logical :: reverted
        at = 0
        reverted = .false.
        item = item + 1
        do
            select case (f%e(pos)%kind)
            case (ED_DATA)
                if (rep_left == 0) rep_left = f%e(pos)%n
                at = pos
                rep_left = rep_left - 1
                if (rep_left == 0) pos = pos + 1
                return
            case (ED_GSTART)
                nstack = nstack + 1
                gstart(nstack) = pos
                gleft(nstack) = f%e(pos)%n
                pos = pos + 1
            case (ED_GEND)
                gleft(nstack) = gleft(nstack) - 1
                if (gleft(nstack) > 0) then
                    pos = gstart(nstack) + 1
                else
                    nstack = nstack - 1
                    pos = pos + 1
                end if
            case (ED_END)
                if (.not. f%has_data .or. reverted) then
                    fmt_error = 'the format '//f%source//' has no edit descriptor for '// &
                                trim(merge('input  ', 'output ', inputting))//' item '//int_text(item)
                    return
                end if
                ! Format reversion: a new record, then from the last top-level group.
                call emit_record()
                if (len(fmt_error) > 0) return
                pos = f%rev
                nstack = 0
                reverted = .true.
            case (ED_COLON)
                pos = pos + 1
            case default
                call control(f%e(pos))
                pos = pos + 1
            end select
        end do
    end function next_data

    !> At the end of the output list: apply control edits up to the next data
    !> edit, a colon or the end of the format, and write the record.
    subroutine fmt_end()
        do
            select case (f%e(pos)%kind)
            case (ED_DATA, ED_END, ED_COLON)
                exit
            case (ED_GSTART)
                nstack = nstack + 1
                gstart(nstack) = pos
                gleft(nstack) = f%e(pos)%n
                pos = pos + 1
            case (ED_GEND)
                gleft(nstack) = gleft(nstack) - 1
                if (gleft(nstack) > 0) then
                    pos = gstart(nstack) + 1
                else
                    nstack = nstack - 1
                    pos = pos + 1
                end if
            case default
                call control(f%e(pos))
                pos = pos + 1
            end select
        end do
        call emit_record(last=.true.)
        f => null()
    end subroutine fmt_end

    subroutine control(e)
        type(edit_t), intent(in) :: e
        integer :: k
        select case (e%kind)
        case (ED_STR)
            if (inputting) then
                fmt_error = 'a character string in a format cannot be used for input'
                return
            end if
            call put(e%text)
        case (ED_X, ED_TR)
            if (inputting .and. in_noadv) in_size = in_size + max(0, min(e%n, rlen - col))
            col = col + e%n
        case (ED_TL); col = max(col - e%n, 0)
        case (ED_T); col = e%n - 1
        case (ED_SLASH)
            do k = 1, e%n
                call emit_record()
            end do
        case (ED_SCALE); scale = e%n
        case (ED_SIGN); sign_mode = trim(e%text)
        case (ED_ROUND); round_mode = e%text
        case (ED_DECIMAL); decimal_mode = e%text
        case (ED_BLANK); blank_mode = e%text
        case (ED_LZ); lz_mode = e%text
        end select
    end subroutine control

    !> Write text at the current position of the record, extending it with
    !> blanks if the position is past its end.
    subroutine put(s)
        character(*), intent(in) :: s
        character(:), allocatable :: tmp
        integer :: need
        need = col + len(s)
        if (need > len(rec)) then
            allocate (character(max(2*len(rec), need)) :: tmp)
            tmp(1:rlen) = rec(1:rlen)
            call move_alloc(tmp, rec)
        end if
        if (col > rlen) rec(rlen + 1:col) = ' '
        rec(col + 1:need) = s
        col = need
        rlen = max(rlen, need)
    end subroutine put

    subroutine emit_record(last)
        logical, intent(in), optional :: last
        logical :: adv
        if (inputting) then
            call next_record()
            if (in_eof .and. len(fmt_error) == 0) fmt_error = 'end of file'
            return
        end if
        if (capturing) then
            ! (The internal file's length and number of records are checked
            ! at the end of the statement.)
            if (.not. allocated(fmt_lens)) allocate (fmt_lens(8))
            if (fmt_nrec == size(fmt_lens)) fmt_lens = [fmt_lens, fmt_lens]
            fmt_nrec = fmt_nrec + 1
            fmt_lens(fmt_nrec) = rlen
            fmt_record = fmt_record//rec(1:rlen)
        else
            adv = .true.
            if (present(last)) adv = dest_advance .or. .not. last
            ! Non-advancing output keeps the blanks of trailing X edits, as
            ! the next output continues from the position reached.
            if (.not. adv .and. col > rlen) call put('')
            call put_out(dest_unit, rec(1:rlen), adv)
        end if
        rlen = 0
        col = 0
    end subroutine emit_record

    !> Write one record to a host unit; a failure is kept in out_ios, out_msg.
    subroutine put_out(unit, text, advancing)
        integer, intent(in) :: unit
        character(*), intent(in) :: text
        logical, intent(in) :: advancing
        character(len=512) :: msg
        integer :: ios
        msg = ''
        if (discard_output .and. unit == 6) return
        if (strip_output .and. unit == 6 .and. advancing) then
            write (unit, '(a)', iostat=ios, iomsg=msg) trim(adjustl(text))
        else if (advancing) then
            write (unit, '(a)', iostat=ios, iomsg=msg) text
        else
            write (unit, '(a)', advance='no', iostat=ios, iomsg=msg) text
        end if
        if (ios /= 0 .and. out_ios == 0) then
            out_ios = ios
            out_msg = trim(msg)
        end if
    end subroutine put_out

    !> The host format for one data edit: modes in effect, then the edit.
    function host_format(e) result(s)
        type(edit_t), intent(in) :: e
        character(:), allocatable :: s
        s = '('
        if (len(sign_mode) > 0) s = s//sign_mode//','
        if (scale /= 0) s = s//int_text(scale)//'P,'
        if (len(round_mode) > 0) s = s//round_mode//','
        if (len(decimal_mode) > 0) s = s//decimal_mode//','
        if (allocated(blank_mode)) then
            if (len(blank_mode) > 0) s = s//blank_mode//','
        end if
        s = s//e%text//')'
    end function host_format

    function type_error(e, what) result(ok)
        type(edit_t), intent(in) :: e
        character(*), intent(in) :: what
        logical :: ok
        ok = .false.
        fmt_error = 'the format gives '//e%text//' for output item '//int_text(item)//', which is '//what
    end function type_error

    !> Place converted text: a fixed width takes the field as written, a zero
    !> width (I0, F0.d, G0) the minimal text.
    subroutine put_field(e, buf)
        type(edit_t), intent(in) :: e
        character(*), intent(in) :: buf
        if (e%w > 0) then
            call put(buf(1:e%w))
        else
            call put(trim(buf))
        end if
    end subroutine put_field

    subroutine fmt_int(v, k)
        integer(i8), intent(in) :: v
        integer, intent(in) :: k
        character(len=1024) :: buf
        integer :: at, ios
        at = next_data()
        if (at == 0) return
        select case (f%e(at)%letter)
        case ('I', 'B', 'O', 'Z', 'G')
        case default
            if (.not. type_error(f%e(at), 'INTEGER('//int_text(k)//')')) return
        end select
        if (f%e(at)%letter == 'I') then
            if (f%e(at)%w == 0 .and. v == 0 .and. index(f%e(at)%text, '.0') == len(f%e(at)%text) - 1) then
                ! (I0.0 of zero: one blank, as gfortran writes it.)
                call put(' ')
            else
                call put_field(f%e(at), int_edit(v, f%e(at)%text))
            end if
            return
        end if
        if (k == 1) then
            write (buf, host_format(f%e(at)), iostat=ios) int(v, kind=int8)
        else if (k == 2) then
            write (buf, host_format(f%e(at)), iostat=ios) int(v, kind=int16)
        else if (k == 4) then
            write (buf, host_format(f%e(at)), iostat=ios) int(v, kind=i4)
        else
            write (buf, host_format(f%e(at)), iostat=ios) v
        end if
        if (ios /= 0) then
            fmt_error = 'cannot write output item '//int_text(item)//' with '//f%e(at)%text
            return
        end if
        call put_field(f%e(at), buf)
    end subroutine fmt_int

    !> INTEGER v edited by text, Iw, Iw.m or I0 (F2018 13.7.2.2), as the
    !> run-time library writes it but without it (an internal WRITE costs some
    !> microseconds on Windows): at least m digits, a plus sign in SP mode,
    !> right-justified in w, w asterisks if it does not fit, and blanks for
    !> zero with m = 0.
    function int_edit(v, text) result(buf)
        integer(i8), intent(in) :: v
        character(*), intent(in) :: text
        character(:), allocatable :: buf
        character(:), allocatable :: digits, sgn
        integer :: w, m, dot
        dot = index(text, '.')
        m = 1
        if (dot > 0) then
            w = digits_value(text(2:dot - 1))
            m = digits_value(text(dot + 1:))
        else
            w = digits_value(text(2:))
        end if
        if (v == 0 .and. m == 0) then
            digits = ''
        else
            digits = int_str(v)
            if (v < 0) digits = digits(2:)
            if (m > len(digits)) digits = repeat('0', m - len(digits))//digits
        end if
        sgn = ''
        if (v < 0) then
            sgn = '-'
        else if (len(digits) > 0 .and. allocated(sign_mode)) then
            if (upper_text(sign_mode) == 'SP') sgn = '+'
        end if
        buf = sgn//digits
        if (w > 0) then
            if (len(buf) > w) then
                buf = repeat('*', w)
            else
                buf = repeat(' ', w - len(buf))//buf
            end if
        end if
    contains
        pure integer function digits_value(s) result(n)
            character(*), intent(in) :: s
            integer :: j
            n = 0
            do j = 1, len(s)
                n = 10*n + (iachar(s(j:j)) - iachar('0'))
            end do
        end function digits_value
        function upper_text(s) result(u)
            character(*), intent(in) :: s
            character(len(s)) :: u
            integer :: j
            do j = 1, len(s)
                u(j:j) = upper_char(s(j:j))
            end do
        end function upper_text
    end function int_edit

    subroutine fmt_real(v, k)
        real(dp), intent(in) :: v
        integer, intent(in) :: k
        character(len=1024) :: buf
        integer :: at, ios
        at = next_data()
        if (at == 0) return
        select case (f%e(at)%letter)
        case ('F', 'E', 'D', 'G')
        case ('B', 'O', 'Z')
            ! (The bits of the value, F2008 10.7.2.4.)
        case default
            if (.not. type_error(f%e(at), 'REAL('//int_text(k)//')')) return
        end select
        if (k == 4) then
            write (buf, host_format(f%e(at)), iostat=ios) real(v, kind=sp)
        else
            write (buf, host_format(f%e(at)), iostat=ios) v
        end if
        if (ios /= 0) then
            fmt_error = 'cannot write output item '//int_text(item)//' with '//f%e(at)%text
            return
        end if
        if (allocated(lz_mode)) then
            if (lz_mode == 'LZS' .or. lz_mode == 'LZP') call leading_zero(f%e(at), buf)
        end if
        call put_field(f%e(at), buf)
    end subroutine fmt_real

    !> A REAL(16) output item: written by the host, as gfortran writes it.
    subroutine fmt_real16(v)
        real(qp), intent(in) :: v
        character(len=1024) :: buf
        integer :: at, ios
        at = next_data()
        if (at == 0) return
        select case (f%e(at)%letter)
        case ('F', 'E', 'D', 'G')
        case ('B', 'O', 'Z')
            ! (The bits of the value, F2008 10.7.2.4.)
        case default
            if (.not. type_error(f%e(at), 'REAL(16)')) return
        end select
        write (buf, host_format(f%e(at)), iostat=ios) v
        if (ios /= 0) then
            fmt_error = 'cannot write output item '//int_text(item)//' with '//f%e(at)%text
            return
        end if
        if (allocated(lz_mode)) then
            if (lz_mode == 'LZS' .or. lz_mode == 'LZP') call leading_zero(f%e(at), buf)
        end if
        call put_field(f%e(at), buf)
    end subroutine fmt_real16

    !> `LZS`: no zero before the decimal symbol when it is the only digit there
    !> (0.25 as .25, the field right-justified); LZP: that zero written (.25,
    !> where gfortran leaves it out for want of room, as 0.25, or asterisks if
    !> the field has no room).
    subroutine leading_zero(e, buf)
        type(edit_t), intent(in) :: e
        character(*), intent(inout) :: buf
        character(:), allocatable :: t
        integer :: w, k, d
        if (e%text(1:min(2, len(e%text))) == 'EN' .or. e%text(1:min(2, len(e%text))) == 'ES') return
        w = e%w
        if (w > 0) then
            t = buf(1:w)
        else
            t = trim(buf)
        end if
        if (index(t, '*') > 0) return
        k = verify(t, ' ')
        if (k == 0) return
        if (t(k:k) == '-' .or. t(k:k) == '+') k = k + 1
        if (k > len(t)) return
        ! d: where the decimal symbol is, if it starts the digits or follows
        ! a lone zero.
        if (lz_mode == 'LZS') then
            if (k + 2 > len(t)) return
            if (t(k:k) /= '0') return
            if (t(k + 1:k + 1) /= '.' .and. t(k + 1:k + 1) /= ',') return
            if (index('0123456789', t(k + 2:k + 2)) == 0) return
            t = ' '//t(1:k - 1)//t(k + 1:)
            if (w <= 0) t = adjustl(t)
            if (w <= 0) t = trim(t)
        else
            d = k
            if (t(d:d) /= '.' .and. t(d:d) /= ',') return
            if (w > 0) then
                if (t(1:1) /= ' ') then
                    t = repeat('*', w)
                else
                    t = t(2:k - 1)//'0'//t(k:)
                end if
            else
                t = t(1:k - 1)//'0'//t(k:)
            end if
        end if
        buf = t
    end subroutine leading_zero

    subroutine fmt_logical(v)
        logical, intent(in) :: v
        character(len=1024) :: buf
        integer :: at, ios
        at = next_data()
        if (at == 0) return
        select case (f%e(at)%letter)
        case ('L', 'G')
        case ('B', 'O', 'Z')
            ! An extension, as in gfortran: the bits of the value, 1 for
            ! .TRUE. and 0 for .FALSE. Not with -std=.
            if (std_level /= 0) then
                fmt_error = 'the format gives '//f%e(at)%text//' for output item '//int_text(item)// &
                            ', which is LOGICAL: B, O and Z editing of LOGICAL is not standard Fortran, '// &
                            'not allowed with '//option_name()
                return
            end if
            write (buf, host_format(f%e(at)), iostat=ios) merge(1, 0, v)
            if (ios /= 0) then
                fmt_error = 'cannot write output item '//int_text(item)//' with '//f%e(at)%text
                return
            end if
            call put_field(f%e(at), buf)
            return
        case default
            if (.not. type_error(f%e(at), 'LOGICAL')) return
        end select
        write (buf, host_format(f%e(at)), iostat=ios) v
        if (ios /= 0) then
            fmt_error = 'cannot write output item '//int_text(item)//' with '//f%e(at)%text
            return
        end if
        call put_field(f%e(at), buf)
    end subroutine fmt_logical

    !> A with no width writes the whole string; Aw right-justifies it in w
    !> columns or keeps its first w characters. G treats it as A.
    subroutine fmt_string(s)
        character(*), intent(in) :: s
        integer :: at, w, code, ios
        character(len=1024) :: buf
        at = next_data()
        if (at == 0) return
        select case (f%e(at)%letter)
        case ('A', 'G')
        case ('B', 'O', 'Z')
            ! An extension, as in gfortran: the code of the first character
            ! (0 for an empty string), edited as an INTEGER. Not with -std=.
            if (std_level /= 0) then
                fmt_error = 'the format gives '//f%e(at)%text//' for output item '//int_text(item)// &
                            ', which is CHARACTER: B, O and Z editing of CHARACTER is not standard Fortran, '// &
                            'not allowed with '//option_name()
                return
            end if
            code = 0
            if (len(s) > 0) code = ichar(s(1:1))
            write (buf, host_format(f%e(at)), iostat=ios) code
            if (ios /= 0) then
                fmt_error = 'cannot write output item '//int_text(item)//' with '//f%e(at)%text
                return
            end if
            call put_field(f%e(at), buf)
            return
        case default
            if (.not. type_error(f%e(at), 'CHARACTER')) return
        end select
        w = f%e(at)%w
        if (f%e(at)%text == 'AT') then
            call put(trim(s))
        else if (w <= 0) then
            call put(s)
        else if (w >= len(s)) then
            call put(repeat(' ', w - len(s))//s)
        else
            call put(s(1:w))
        end if
    end subroutine fmt_string

end module sf_format
