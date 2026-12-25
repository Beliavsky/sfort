! SPDX-License-Identifier: MIT
!> Free-form Fortran tokenizer. It handles the full free-form token syntax
!> (continuation, comments, strings, dotted operators, kind suffixes), not just
!> the constructs the current milestone executes.
module sf_lexer
    use sf_base, only: lower, die, EXIT_SOURCE_ERROR
    use sf_std, only: std_extension
    implicit none
    private
    public :: token_list_t, tokenize, T_EOF, T_EOS, T_NAME, T_INT, T_REAL, T_STR, T_OP, T_LOGIC, T_BOZ, T_CKIND

    integer, parameter :: T_EOF = 0, T_EOS = 1, T_NAME = 2, T_INT = 3, T_REAL = 4, &
                          T_STR = 5, T_OP = 6, T_LOGIC = 7, T_BOZ = 8, &
                          !> The kind of the CHARACTER literal after it: 1 of 1_'a', tfc of tfc_'a'.
                          T_CKIND = 9

    !> Token texts live in one buffer; token i is text(first(i):last(i)).
    type :: token_list_t
        integer :: n = 0
        integer, allocatable :: kind(:), line(:), col(:), first(:), last(:)
        character(:), allocatable :: text
        integer :: ntext = 0
    contains
        procedure :: str => token_str
    end type token_list_t

    character(*), parameter :: LF = achar(10), TAB = achar(9)

contains

    function token_str(self, i) result(s)
        class(token_list_t), intent(in) :: self
        integer, intent(in) :: i
        character(:), allocatable :: s
        s = self%text(self%first(i):self%last(i))
    end function token_str

    !> Append a token of kind, text, line and column to token list tl.
    subroutine push(tl, kind, text, line, col)
        type(token_list_t), intent(inout) :: tl
        integer, intent(in) :: kind, line, col
        character(*), intent(in) :: text
        integer, allocatable :: tmp(:)
        character(:), allocatable :: tbuf
        integer :: cap
        if (.not. allocated(tl%kind)) then
            allocate (tl%kind(1024), tl%line(1024), tl%col(1024), tl%first(1024), tl%last(1024))
            allocate (character(4096) :: tl%text)
        end if
        cap = size(tl%kind)
        if (tl%n == cap) then
            call grow(tl%kind); call grow(tl%line); call grow(tl%col)
            call grow(tl%first); call grow(tl%last)
        end if
        do while (tl%ntext + len(text) > len(tl%text))
            allocate (character(2*len(tl%text)) :: tbuf)
            tbuf(1:tl%ntext) = tl%text(1:tl%ntext)
            call move_alloc(tbuf, tl%text)
        end do
        tl%n = tl%n + 1
        tl%kind(tl%n) = kind
        tl%line(tl%n) = line
        tl%col(tl%n) = col
        tl%first(tl%n) = tl%ntext + 1
        tl%text(tl%ntext + 1:tl%ntext + len(text)) = text
        tl%ntext = tl%ntext + len(text)
        tl%last(tl%n) = tl%ntext
    contains
        subroutine grow(a)
            integer, allocatable, intent(inout) :: a(:)
            allocate (tmp(2*size(a)))
            tmp(1:size(a)) = a
            call move_alloc(tmp, a)
        end subroutine grow
    end subroutine push

    logical function is_letter(c)
        character, intent(in) :: c
        is_letter = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
    end function is_letter

    logical function is_digit(c)
        character, intent(in) :: c
        is_digit = c >= '0' .and. c <= '9'
    end function is_digit

    logical function is_name_char(c)
        character, intent(in) :: c
        is_name_char = is_letter(c) .or. is_digit(c) .or. c == '_'
    end function is_name_char

    logical function is_dot_word(w)
        character(*), intent(in) :: w
        select case (w)
        case ('eq', 'ne', 'lt', 'le', 'gt', 'ge', 'and', 'or', 'not', 'eqv', 'neqv', 'true', 'false')
            is_dot_word = .true.
        case default
            is_dot_word = .false.
        end select
    end function is_dot_word

    !> If src(i) is '.' starting a dotted operator or logical literal, return the
    !> lower-case word between the dots and the index just past the closing dot.
    subroutine dot_word(src, i, word, next)
        character(*), intent(in) :: src
        integer, intent(in) :: i
        character(:), allocatable, intent(out) :: word
        integer, intent(out) :: next
        integer :: j
        word = ''
        next = 0
        j = i + 1
        do while (j <= len(src))
            if (.not. is_letter(src(j:j))) exit
            j = j + 1
        end do
        if (j > i + 1 .and. j <= len(src)) then
            if (src(j:j) == '.') then
                ! A known operator or logical literal, or a defined operator .name.
                if (is_dot_word(lower(src(i + 1:j - 1))) .or. j - i - 1 <= 63) then
                    word = lower(src(i + 1:j - 1))
                    next = j + 1
                end if
            end if
        end if
    end subroutine dot_word

    !> The defined operators of the program, operator(.name.) anywhere in
    !> src (interfaces, GENERIC bindings, renames in USE): their names, for
    !> telling a.name.b from a component selector a.name.
    subroutine find_defined_operators(src, ops)
        character(*), intent(in) :: src
        character(63), allocatable, intent(out) :: ops(:)
        character(:), allocatable :: low
        integer :: p, k, j, from
        allocate (ops(0))
        low = lower(src)
        from = 1
        do
            p = index(low(from:), 'operator')
            if (p == 0) exit
            k = from + p - 1 + 8
            from = k
            do while (k <= len(low))
                if (low(k:k) /= ' ' .and. low(k:k) /= TAB) exit
                k = k + 1
            end do
            if (k > len(low)) exit
            if (low(k:k) /= '(') cycle
            k = k + 1
            do while (k <= len(low))
                if (low(k:k) /= ' ' .and. low(k:k) /= TAB) exit
                k = k + 1
            end do
            if (k >= len(low)) exit
            if (low(k:k) /= '.') cycle
            j = k + 1
            do while (j <= len(low))
                if (.not. is_letter(low(j:j))) exit
                j = j + 1
            end do
            if (j > len(low) .or. j == k + 1) cycle
            if (low(j:j) /= '.') cycle
            if (.not. any(ops == low(k + 1:j - 1))) ops = [character(63) :: ops, low(k + 1:j - 1)]
        end do
    end subroutine find_defined_operators

    !> True when only blanks or a comment follow position i on its line.
    logical function rest_blank(src, i)
        character(*), intent(in) :: src
        integer, intent(in) :: i
        integer :: j
        rest_blank = .true.
        do j = i, len(src)
            if (src(j:j) == LF .or. src(j:j) == '!') return
            if (src(j:j) /= ' ' .and. src(j:j) /= TAB) then
                rest_blank = .false.
                return
            end if
        end do
    end function rest_blank

    !> After a continuation '&' at index i, move to the first significant
    !> character of the next noncomment line, skipping an optional leading '&'.
    !> With in_string, blanks before the continued text belong to the string
    !> unless a leading '&' is present.
    subroutine continue_line(src, i, line, line_start, in_string)
        character(*), intent(in) :: src
        integer, intent(inout) :: i, line, line_start
        logical, intent(in) :: in_string
        integer :: j
        do
            do while (i <= len(src))
                if (src(i:i) == LF) exit
                i = i + 1
            end do
            if (i > len(src)) call die(line, 1, 'continuation line expected after "&"', EXIT_SOURCE_ERROR)
            i = i + 1
            line = line + 1
            line_start = i
            j = i
            do while (j <= len(src))
                if (src(j:j) /= ' ' .and. src(j:j) /= TAB) exit
                j = j + 1
            end do
            if (j > len(src)) call die(line, 1, 'continuation line expected after "&"', EXIT_SOURCE_ERROR)
            if (src(j:j) == LF .or. src(j:j) == '!') cycle
            if (src(j:j) == '&') then
                i = j + 1
            else if (.not. in_string) then
                i = j
            end if
            return
        end do
    end subroutine continue_line

    !> Split free-form source text src into tokens tl: names (lower case),
    !> numbers, strings, operators (dotted ones too), BOZ constants and end of
    !> statement, each with its line and column. Continuation lines are joined,
    !> comments dropped, and a semicolon ends a statement.
    subroutine tokenize(src, tl)
        character(*), intent(in) :: src
        type(token_list_t), intent(out) :: tl
        integer :: i, n, line, line_start, start, col, next, j, k2, line2, start2
        character :: c, q
        character(:), allocatable :: word, buf
        logical :: is_real
        character(63), allocatable :: defined_ops(:)

        n = len(src)
        call find_defined_operators(src, defined_ops)
        i = 1
        line = 1
        line_start = 1
        do while (i <= n)
            c = src(i:i)
            col = i - line_start + 1
            if (c == ' ' .or. c == TAB) then
                i = i + 1
            else if (c == LF) then
                call push(tl, T_EOS, '', line, col)
                i = i + 1
                line = line + 1
                line_start = i
            else if (c == '!') then
                do while (i <= n)
                    if (src(i:i) == LF) exit
                    i = i + 1
                end do
            else if (c == ';') then
                call push(tl, T_EOS, '', line, col)
                i = i + 1
            else if (c == '&') then
                if (.not. rest_blank(src, i + 1)) &
                    call die(line, col, '"&" is only valid at the end or start of a line', EXIT_SOURCE_ERROR)
                call continue_line(src, i, line, line_start, .false.)
            else if (is_letter(c)) then
                start = i
                do while (i <= n)
                    if (.not. is_name_char(src(i:i))) exit
                    i = i + 1
                end do
                if (i == start + 1 .and. i <= n) then
                    if (index('bozBOZ', c) > 0 .and. (src(i:i) == "'" .or. src(i:i) == '"')) then
                        call boz_constant()
                        cycle
                    end if
                    if (index('xX', c) > 0 .and. (src(i:i) == "'" .or. src(i:i) == '"')) &
                        call die(line, col, 'a hexadecimal BOZ literal constant is written with Z, not the '// &
                                 'nonstandard X', EXIT_SOURCE_ERROR)
                end if
                call push(tl, T_NAME, lower(src(start:i - 1)), line, col)
            else if (is_digit(c) .or. (c == '.' .and. i < n .and. is_digit(src(min(i + 1, n):min(i + 1, n))))) then
                start = i
                is_real = .false.
                do while (i <= n)
                    if (.not. is_digit(src(i:i))) exit
                    i = i + 1
                end do
                if (i <= n) then
                    if (src(i:i) == '.') then
                        call dot_word(src, i, word, next)
                        if (next == 0) then
                            is_real = .true.
                            i = i + 1
                            do while (i <= n)
                                if (.not. is_digit(src(i:i))) exit
                                i = i + 1
                            end do
                        end if
                    end if
                end if
                if (i < n) then
                    ! (Q, quad precision, is a GNU extension: the parser.)
                    if (index('eEdDqQ', src(i:i)) > 0) then
                        if (is_digit(src(i + 1:i + 1))) then
                            is_real = .true.
                            i = i + 1
                        else if (i + 1 < n .and. index('+-', src(i + 1:i + 1)) > 0) then
                            if (is_digit(src(i + 2:i + 2))) then
                                is_real = .true.
                                i = i + 2
                            end if
                        end if
                        if (is_real) then
                            do while (i <= n)
                                if (.not. is_digit(src(i:i))) exit
                                i = i + 1
                            end do
                        end if
                    end if
                end if
                if (i < n) then
                    if (src(i:i) == '_' .and. (src(i + 1:i + 1) == '"' .or. src(i + 1:i + 1) == "'") &
                        .and. .not. is_real) then
                        ! (The kind of a CHARACTER literal, 1_'a': the
                        ! literal's code below takes it.)
                        i = i + 1
                    else if (src(i:i) == '_' .and. is_name_char(src(i + 1:i + 1))) then
                        i = i + 1
                        do while (i <= n)
                            if (.not. is_name_char(src(i:i))) exit
                            i = i + 1
                        end do
                    end if
                end if
                if (is_real) then
                    call push(tl, T_REAL, lower(src(start:i - 1)), line, col)
                else
                    call push(tl, T_INT, lower(src(start:i - 1)), line, col)
                end if
            else if (c == '"' .or. c == "'") then
                if (i > 1 .and. tl%n > 0) then
                    if (src(i - 1:i - 1) == '_' .and. (tl%kind(tl%n) == T_NAME .or. tl%kind(tl%n) == T_INT)) then
                        ! A kind before the literal, kind_'text': the token
                        ! before it, without its "_", is the kind.
                        if (tl%text(tl%last(tl%n):tl%last(tl%n)) == '_' .and. tl%last(tl%n) > tl%first(tl%n)) then
                            tl%kind(tl%n) = T_CKIND
                            tl%last(tl%n) = tl%last(tl%n) - 1
                        end if
                    end if
                end if
                q = c
                buf = ''
                i = i + 1
                do
                    if (i > n) call die(line, col, 'unterminated character literal', EXIT_SOURCE_ERROR)
                    if (src(i:i) == LF) call die(line, col, 'unterminated character literal', EXIT_SOURCE_ERROR)
                    if (src(i:i) == q) then
                        if (i < n) then
                            if (src(i + 1:i + 1) == q) then
                                buf = buf//q
                                i = i + 2
                                cycle
                            end if
                            ! A doubled quote split by a continuation, 'it'&
                            ! &'s' (as fixed form writes one at column 72).
                            if (src(i + 1:i + 1) == '&' .and. string_end(i + 2)) then
                                k2 = i + 1
                                line2 = line
                                start2 = line_start
                                call continue_line(src, k2, line2, start2, .true.)
                                if (k2 <= n) then
                                    if (src(k2:k2) == q) then
                                        buf = buf//q
                                        i = k2 + 1
                                        line = line2
                                        line_start = start2
                                        cycle
                                    end if
                                end if
                            end if
                        end if
                        i = i + 1
                        exit
                    else if (src(i:i) == '&' .and. string_end(i + 1)) then
                        call continue_line(src, i, line, line_start, .true.)
                    else
                        buf = buf//src(i:i)
                        i = i + 1
                    end if
                end do
                if (i <= n) then
                    if (index('bozxBOZX', src(i:i)) > 0) then
                        if (i == n) then
                            call postfix_boz()
                        else if (.not. is_name_char(src(i + 1:i + 1))) then
                            call postfix_boz()
                        end if
                    end if
                end if
                call push(tl, T_STR, buf, line, col)
            else if (c == '.' .and. component_dot()) then
                ! (An extension, as in Intel Fortran: p.x for p%x.)
                call std_extension('A period as a component selector (p.x for p%x)', line, col)
                call push(tl, T_OP, '%', line, col)
                i = i + 1
            else if (c == '.') then
                call dot_word(src, i, word, next)
                if (next == 0 .and. i < n) then
                    if (src(i + 1:i + 1) == '.') then
                        ! ".." of an assumed-rank array, x(..).
                        call push(tl, T_OP, '..', line, col)
                        i = i + 2
                        cycle
                    end if
                end if
                if (next == 0) call die(line, col, 'unrecognized "." operator', EXIT_SOURCE_ERROR)
                select case (word)
                case ('true', 'false')
                    ! (A kind, .true._1 or .false._c_bool: the token is
                    ! "true_1".)
                    if (next < n) then
                        if (src(next:next) == '_' .and. is_name_char(src(next + 1:next + 1))) then
                            j = next + 1
                            do while (j <= n)
                                if (.not. is_name_char(src(j:j))) exit
                                j = j + 1
                            end do
                            word = word//'_'//lower(src(next + 1:j - 1))
                            next = j
                        end if
                    end if
                    call push(tl, T_LOGIC, word, line, col)
                case ('eq'); call push(tl, T_OP, '==', line, col)
                case ('ne'); call push(tl, T_OP, '/=', line, col)
                case ('lt'); call push(tl, T_OP, '<', line, col)
                case ('le'); call push(tl, T_OP, '<=', line, col)
                case ('gt'); call push(tl, T_OP, '>', line, col)
                case ('ge'); call push(tl, T_OP, '>=', line, col)
                case default
                    call push(tl, T_OP, '.'//word//'.', line, col)
                end select
                i = next
            else
                if (i < n) then
                    select case (src(i:i + 1))
                    case ('**', '//', '==', '/=', '<=', '>=', '=>', '::')
                        call push(tl, T_OP, src(i:i + 1), line, col)
                        i = i + 2
                        cycle
                    end select
                end if
                if (c == '#' .and. col == 1) call die(line, col, 'preprocessor lines, such as #ifdef, are '// &
                                                      'only for preprocessed files: give -cpp, or name the '// &
                                                      'file .F90', EXIT_SOURCE_ERROR)
                if (index('+-*/()=,<>:%[]?@', c) == 0) &
                    call die(line, col, 'unexpected character "'//c//'"', EXIT_SOURCE_ERROR)
                call push(tl, T_OP, c, line, col)
                i = i + 1
            end if
        end do
        call push(tl, T_EOS, '', line, i - line_start + 1)
        call push(tl, T_EOF, '', line, i - line_start + 1)
    contains
        !> Whether the "." at src(i) selects a component (p.x, a(i).x, the
        !> extension of Intel Fortran and DEC): after a name or ")", before
        !> a name, and not an intrinsic operator or logical constant (.eq.,
        !> .and., .true., ...) nor a defined operator of the program.
        logical function component_dot() result(yes)
            character(:), allocatable :: w
            integer :: nx, prev
            yes = .false.
            if (i >= n .or. tl%n == 0) return
            if (.not. is_letter(src(i + 1:i + 1))) return
            prev = tl%n
            if (tl%kind(prev) /= T_NAME .and. .not. (tl%kind(prev) == T_OP .and. tl%str(prev) == ')')) return
            ! (No blank before it: "x .op. y".)
            if (i > 1) then
                if (src(i - 1:i - 1) == ' ' .or. src(i - 1:i - 1) == TAB) return
            end if
            call dot_word(src, i, w, nx)
            if (nx == 0) then
                yes = .true.
            else
                yes = .not. is_dot_word(w) .and. .not. any(defined_ops == w)
            end if
        end function component_dot

        !> A BOZ literal constant, such as z'ff', b"101" or o'17': the token is the
        !> letter followed by the digits, as in "zff".
        subroutine boz_constant()
            character(:), allocatable :: digits, allowed
            character :: letter
            letter = lower(c)
            q = src(i:i)
            i = i + 1
            start = i
            do while (i <= n)
                if (src(i:i) == q .or. src(i:i) == LF) exit
                i = i + 1
            end do
            if (i > n) call die(line, col, 'unterminated BOZ literal constant', EXIT_SOURCE_ERROR)
            if (src(i:i) /= q) call die(line, col, 'unterminated BOZ literal constant', EXIT_SOURCE_ERROR)
            digits = lower(src(start:i - 1))
            i = i + 1
            select case (letter)
            case ('b'); allowed = '01'
            case ('o'); allowed = '01234567'
            case default; allowed = '0123456789abcdef'
            end select
            if (len(digits) == 0) call die(line, col, 'a BOZ literal constant needs at least one digit', &
                                           EXIT_SOURCE_ERROR)
            if (verify(digits, allowed) > 0) call die(line, col, '"'//digits(verify(digits, allowed): &
                verify(digits, allowed))//'" is not a valid digit in a BOZ literal constant', EXIT_SOURCE_ERROR)
            call push(tl, T_BOZ, letter//digits, line, col)
        end subroutine boz_constant

        subroutine postfix_boz()
            call die(line, col, 'a BOZ literal constant is written with its letter first, as in z''ff'', '// &
                     'not in the nonstandard form ''ff''z', EXIT_SOURCE_ERROR)
        end subroutine postfix_boz

        !> Whether only blanks follow index j on its line: an '&' in a
        !> character literal continues it only when it is the last nonblank
        !> character, with no comment after it (F2018 6.3.2.4), since a '!'
        !> there is part of the literal.
        logical function string_end(j) result(yes)
            integer, value :: j
            integer :: m
            yes = .true.
            do m = j, n
                if (src(m:m) == LF .or. src(m:m) == achar(13)) return
                if (src(m:m) /= ' ' .and. src(m:m) /= TAB) then
                    yes = .false.
                    return
                end if
            end do
        end function string_end
    end subroutine tokenize

end module sf_lexer
