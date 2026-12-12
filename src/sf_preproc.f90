! SPDX-License-Identifier: MIT
!> The C preprocessor, as gfortran runs it (cpp in traditional mode) for .F90
!> files and with -cpp: #define and #undef (object-like and function-like
!> macros), #if, #ifdef, #ifndef, #elif, #elifdef, #elifndef, #else and
!> #endif, #include, #error and #warning. The driver gives it one line at a
!> time; a directive, and a line that is not compiled, become blank lines, so
!> that line numbers stay those of the file. Macros are replaced outside
!> strings (in comments too, as cpp does; a quote in a comment starts a
!> string that runs to the end of the line).
module sf_preproc
    use sf_base
    implicit none
    private
    public :: cpp_reset, cpp_define, cpp_undef, cpp_line, cpp_begin_file, cpp_end_file

    type :: macro_t
        character(:), allocatable :: name, body
        !> The parameters (np of them; -1 for an object-like macro), and
        !> whether the last is ... (__VA_ARGS__).
        integer :: np = -1
        type(string_t), allocatable :: params(:)
        logical :: variadic = .false.
    end type macro_t

    type :: string_t
        character(:), allocatable :: s
    end type string_t

    type(macro_t), allocatable :: macros(:)
    integer :: nmacros = 0

    !> The open conditionals: state 1 compiling this branch, 0 looking for
    !> the branch to compile, 2 a branch was compiled (or the enclosing one
    !> is skipped); whether #else was seen; where each began, and its kind.
    integer, parameter :: MAX_DEPTH = 256
    integer :: depth = 0
    integer :: cond_state(MAX_DEPTH), cond_line(MAX_DEPTH), cond_col(MAX_DEPTH)
    logical :: cond_else(MAX_DEPTH)
    character(8) :: cond_kind(MAX_DEPTH)

    !> A directive continued with a backslash: the text so far.
    character(:), allocatable :: pending

    !> For __LINE__ and __FILE__, and error messages.
    integer :: cur_line = 0, cur_local = 0
    character(:), allocatable :: cur_file

contains

    !> Forget the macros (each file given to sfort starts afresh, as gfortran
    !> compiles each file by itself) and define the predefined ones.
    subroutine cpp_reset()
        nmacros = 0
        depth = 0
        if (allocated(pending)) deallocate (pending)
        if (.not. allocated(macros)) allocate (macros(64))
        call cpp_define('__GFORTRAN__')
        call cpp_define('_LANGUAGE_FORTRAN')
        call cpp_define('__SFORT__')
    end subroutine cpp_reset

    !> `-D`: "NAME" (defined as 1), "NAME=VALUE" or "NAME(a,b)=BODY".
    subroutine cpp_define(spec)
        character(*), intent(in) :: spec
        integer :: k
        k = index(spec, '=')
        if (k == 0) then
            call define_text(spec//' 1', 0, 0)
        else
            call define_text(spec(1:k - 1)//' '//spec(k + 1:), 0, 0)
        end if
    end subroutine cpp_define

    subroutine cpp_undef(name)
        character(*), intent(in) :: name
        integer :: m
        m = find_macro(name)
        if (m == 0) return
        macros(m) = macros(nmacros)
        nmacros = nmacros - 1
    end subroutine cpp_undef

    !> Where the conditionals of a file start: cpp_end_file checks that all
    !> that the file opened are closed.
    integer function cpp_begin_file() result(d)
        d = depth
    end function cpp_begin_file

    subroutine cpp_end_file(d)
        integer, intent(in) :: d
        if (allocated(pending)) deallocate (pending)
        if (depth > d) call die(cond_line(depth), cond_col(depth), 'unterminated #'//trim(cond_kind(depth)), &
                                EXIT_SOURCE_ERROR)
    end subroutine cpp_end_file

    !> Line s, line local of file fname (line of the whole source, for
    !> errors): out is what is compiled; inc the file a #include names ('' for
    !> none), which the driver reads in its place.
    subroutine cpp_line(s, line, local, fname, out, inc)
        character(*), intent(in) :: s, fname
        integer, intent(in) :: line, local
        character(:), allocatable, intent(out) :: out, inc
        character(:), allocatable :: t
        integer :: k
        cur_line = line
        cur_local = local
        cur_file = fname
        out = ''
        inc = ''
        if (allocated(pending)) then
            t = pending//s
            deallocate (pending)
        else
            t = s
        end if
        k = verify(t, ' '//achar(9))
        if (k == 0) then
            if (.not. skipping()) out = t
            return
        end if
        if (t(k:k) /= '#') then
            if (.not. skipping()) out = expand(t, ' ')
            return
        end if
        if (t(len(t):len(t)) == '\') then
            pending = t(1:len(t) - 1)
            return
        end if
        call directive(t, k + 1, inc)
    end subroutine cpp_line

    logical function skipping()
        skipping = .false.
        if (depth > 0) skipping = cond_state(depth) /= 1
    end function skipping

    !> The directive in t, whose name starts at or after column p.
    subroutine directive(t, p, inc)
        character(*), intent(in) :: t
        integer, intent(in) :: p
        character(:), allocatable, intent(inout) :: inc
        character(:), allocatable :: name, rest
        integer :: i, j, col
        logical :: outer_skip
        i = p
        do while (i <= len(t))
            if (t(i:i) /= ' ' .and. t(i:i) /= achar(9)) exit
            i = i + 1
        end do
        col = i
        j = i
        do while (j <= len(t))
            if (.not. ident_char(t(j:j))) exit
            j = j + 1
        end do
        name = t(i:j - 1)
        rest = adjustl(t(j:))
        rest = trim(rest)
        select case (name)
        case ('if', 'ifdef', 'ifndef')
            if (depth == MAX_DEPTH) call die(cur_line, col, '#if is nested too deeply', EXIT_SOURCE_ERROR)
            outer_skip = skipping()
            depth = depth + 1
            cond_line(depth) = cur_line
            cond_col(depth) = col
            cond_kind(depth) = name
            cond_else(depth) = .false.
            if (outer_skip) then
                cond_state(depth) = 2
            else
                cond_state(depth) = merge(1, 0, test(name, rest, col))
            end if
        case ('elif', 'elifdef', 'elifndef')
            if (depth == 0) call die(cur_line, col, '#'//name//' without #if', EXIT_SOURCE_ERROR)
            if (cond_else(depth)) call die(cur_line, col, '#'//name//' after #else', EXIT_SOURCE_ERROR)
            if (cond_state(depth) == 1) then
                cond_state(depth) = 2
            else if (cond_state(depth) == 0) then
                cond_state(depth) = merge(1, 0, test(name(3:), rest, col))
            end if
        case ('else')
            if (depth == 0) call die(cur_line, col, '#else without #if', EXIT_SOURCE_ERROR)
            if (cond_else(depth)) call die(cur_line, col, '#else after #else', EXIT_SOURCE_ERROR)
            cond_else(depth) = .true.
            if (cond_state(depth) == 1) then
                cond_state(depth) = 2
            else if (cond_state(depth) == 0) then
                cond_state(depth) = 1
            end if
        case ('endif')
            if (depth == 0) call die(cur_line, col, '#endif without #if', EXIT_SOURCE_ERROR)
            depth = depth - 1
        case default
            if (skipping()) return
            select case (name)
            case ('define')
                if (len(rest) == 0) call die(cur_line, col, 'no macro name given in #define directive', &
                                             EXIT_SOURCE_ERROR)
                call define_text(rest, cur_line, col)
            case ('undef')
                if (len(rest) == 0) call die(cur_line, col, 'no macro name given in #undef directive', &
                                             EXIT_SOURCE_ERROR)
                call cpp_undef(macro_name(rest, col))
            case ('include')
                inc = include_name(rest, col)
            case ('error')
                call die(cur_line, col, '#error '//rest, EXIT_SOURCE_ERROR)
            case ('warning')
                call warn(cur_line, col, '#warning '//rest)
            case ('', 'pragma', 'line', 'ident')
                ! (A null directive; #pragma, #line and #ident are ignored.)
            case default
                ! (A line marker, # 12 "file", as fypp writes, is ignored.)
                if (verify(name, '0123456789') == 0) return
                call die(cur_line, col, 'invalid preprocessing directive #'//name, EXIT_SOURCE_ERROR)
            end select
        end select
    end subroutine directive

    !> The condition of #if (kind 'if'), #ifdef ('ifdef') or #ifndef.
    logical function test(kind, rest, col) result(yes)
        character(*), intent(in) :: kind, rest
        integer, intent(in) :: col
        select case (kind)
        case ('if')
            if (len(rest) == 0) call die(cur_line, col, '#if with no expression', EXIT_SOURCE_ERROR)
            yes = eval_if(rest, col) /= 0
        case ('ifdef', 'def')
            if (len(rest) == 0) call die(cur_line, col, 'no macro name given in #'//kind//' directive', &
                                         EXIT_SOURCE_ERROR)
            yes = is_defined(macro_name(rest, col))
        case default
            if (len(rest) == 0) call die(cur_line, col, 'no macro name given in #'//kind//' directive', &
                                         EXIT_SOURCE_ERROR)
            yes = .not. is_defined(macro_name(rest, col))
        end select
    end function test

    !> The identifier at the start of t.
    function macro_name(t, col) result(name)
        character(*), intent(in) :: t
        integer, intent(in) :: col
        character(:), allocatable :: name
        integer :: j
        j = 1
        do while (j <= len(t))
            if (.not. ident_char(t(j:j))) exit
            j = j + 1
        end do
        name = t(1:j - 1)
        if (len(name) == 0) call die(cur_line, col, 'macro names must be identifiers', EXIT_SOURCE_ERROR)
        if (index('0123456789', name(1:1)) > 0) call die(cur_line, col, 'macro names must be identifiers', &
                                                         EXIT_SOURCE_ERROR)
    end function macro_name

    logical function is_defined(name)
        character(*), intent(in) :: name
        is_defined = find_macro(name) > 0
        if (.not. is_defined) is_defined = name == '__LINE__' .or. name == '__FILE__' .or. &
                                           name == '__DATE__' .or. name == '__TIME__'
    end function is_defined

    !> #include "name" (or <name>).
    function include_name(rest, col) result(name)
        character(*), intent(in) :: rest
        integer, intent(in) :: col
        character(:), allocatable :: name
        character(1) :: close
        integer :: k
        name = ''
        if (len(rest) >= 2) then
            close = merge('>', rest(1:1), rest(1:1) == '<')
            if (rest(1:1) == '"' .or. rest(1:1) == '<') then
                k = index(rest(2:), close)
                if (k > 1) name = rest(2:k)
            end if
        end if
        if (len(name) == 0) call die(cur_line, col, '#include expects "FILENAME" or <FILENAME>', EXIT_SOURCE_ERROR)
    end function include_name

    !> #define t: NAME BODY, or NAME(params) BODY (no space before the "(").
    subroutine define_text(t, line, col)
        character(*), intent(in) :: t
        integer, intent(in) :: line, col
        type(macro_t) :: m
        type(macro_t), allocatable :: tmp(:)
        character(:), allocatable :: plist, p
        integer :: j, k, q
        j = 1
        do while (j <= len(t))
            if (.not. ident_char(t(j:j))) exit
            j = j + 1
        end do
        m%name = t(1:j - 1)
        if (len(m%name) == 0) call die(line, col, 'macro names must be identifiers', EXIT_SOURCE_ERROR)
        if (index('0123456789', m%name(1:1)) > 0) call die(line, col, 'macro names must be identifiers', &
                                                           EXIT_SOURCE_ERROR)
        if (m%name == 'defined') call die(line, col, '"defined" cannot be used as a macro name', EXIT_SOURCE_ERROR)
        allocate (m%params(0))
        if (j <= len(t)) then
            if (t(j:j) == '(') then
                k = index(t(j:), ')')
                if (k == 0) call die(line, col, 'missing ")" in the parameters of macro "'//m%name//'"', &
                                     EXIT_SOURCE_ERROR)
                plist = t(j + 1:j + k - 2)
                j = j + k
                m%np = 0
                do while (len_trim(plist) > 0)
                    q = index(plist, ',')
                    if (q == 0) q = len(plist) + 1
                    p = trim(adjustl(plist(1:q - 1)))
                    if (p == '...') then
                        call die(line, col, 'variadic macros (...) are not supported: gfortran''s preprocessor '// &
                                 '(cpp in traditional mode) has none', EXIT_SOURCE_ERROR)
                    else if (len(p) == 0) then
                        call die(line, col, 'a parameter of macro "'//m%name//'" is missing', EXIT_SOURCE_ERROR)
                    end if
                    m%params = [m%params, string_t(p)]
                    m%np = m%np + 1
                    if (q > len(plist)) exit
                    plist = plist(q + 1:)
                    if (len_trim(plist) == 0) call die(line, col, 'a parameter of macro "'//m%name//'" is missing', &
                                                       EXIT_SOURCE_ERROR)
                end do
            end if
        end if
        m%body = trim(adjustl(t(j:)))
        call cpp_undef(m%name)
        if (nmacros == size(macros)) then
            allocate (tmp(2*nmacros))
            tmp(1:nmacros) = macros(1:nmacros)
            call move_alloc(tmp, macros)
        end if
        nmacros = nmacros + 1
        macros(nmacros) = m
    end subroutine define_text

    integer function find_macro(name) result(m)
        character(*), intent(in) :: name
        do m = nmacros, 1, -1
            if (macros(m)%name == name) return
        end do
        m = 0
    end function find_macro

    pure logical function ident_char(c)
        character, intent(in) :: c
        ident_char = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z') .or. (c >= '0' .and. c <= '9') .or. &
                     c == '_'
    end function ident_char

    !> t with its macros replaced; guard holds the names being replaced
    !> (" A B "), which are not replaced again.
    recursive function expand(t, guard) result(r)
        character(*), intent(in) :: t, guard
        character(:), allocatable :: r, name
        type(string_t), allocatable :: args(:)
        integer :: i, j, k, n, m, close
        character(1) :: c
        r = ''
        n = len(t)
        i = 1
        do while (i <= n)
            c = t(i:i)
            if (c == '"' .or. c == "'") then
                ! A string: to its closing quote, or the end of the line.
                k = index(t(i + 1:), c)
                j = merge(n, i + k, k == 0)
                r = r//t(i:j)
                i = j + 1
                cycle
            end if
            if (.not. ident_char(c)) then
                r = r//c
                i = i + 1
                cycle
            end if
            j = i
            do while (j <= n)
                if (.not. ident_char(t(j:j)) .and. t(j:j) /= '.') exit
                if (t(j:j) == '.' .and. index('0123456789', c) == 0) exit
                j = j + 1
            end do
            if (index('0123456789', c) > 0) then
                ! (A number, such as 1.5e3_dp: no macro in it.)
                r = r//t(i:j - 1)
                i = j
                cycle
            end if
            name = t(i:j - 1)
            m = find_macro(name)
            if (index(guard, ' '//name//' ') > 0) m = -1
            if (m == 0) then
                select case (name)
                case ('__LINE__')
                    r = r//int_str(int(cur_local, i8))
                case ('__FILE__')
                    ! (Backslashes doubled, as cpp writes a C string.)
                    r = r//'"'//c_escaped(cur_file)//'"'
                case ('__DATE__')
                    r = r//'"'//date_text()//'"'
                case ('__TIME__')
                    r = r//'"'//time_text()//'"'
                case default
                    r = r//name
                end select
                i = j
                cycle
            end if
            if (m < 0) then
                r = r//name
                i = j
                cycle
            end if
            if (macros(m)%np < 0) then
                r = r//expand(macros(m)%body, guard//name//' ')
                i = j
                cycle
            end if
            ! A function-like macro: replaced only when "(" follows.
            k = j
            do while (k <= n)
                if (t(k:k) /= ' ' .and. t(k:k) /= achar(9)) exit
                k = k + 1
            end do
            if (k > n) then
                r = r//name
                i = j
                cycle
            end if
            if (t(k:k) /= '(') then
                r = r//name
                i = j
                cycle
            end if
            call split_args(t, k, name, args, close)
            r = r//expand(substitute(macros(m), args), guard//name//' ')
            i = close + 1
        end do
    end function expand

    !> The arguments of a macro call whose "(" is t(k:k); close is where its
    !> ")" is.
    subroutine split_args(t, k, name, args, close)
        character(*), intent(in) :: t, name
        integer, intent(in) :: k
        type(string_t), allocatable, intent(out) :: args(:)
        integer, intent(out) :: close
        integer :: i, lev, start, q
        character(1) :: c
        allocate (args(0))
        lev = 1
        start = k + 1
        i = k + 1
        close = 0
        do while (i <= len(t))
            c = t(i:i)
            if (c == '"' .or. c == "'") then
                q = index(t(i + 1:), c)
                if (q == 0) exit
                i = i + q + 1
                cycle
            end if
            if (c == '(') lev = lev + 1
            if (c == ')') then
                lev = lev - 1
                if (lev == 0) then
                    args = [args, string_t(t(start:i - 1))]
                    close = i
                    return
                end if
            end if
            if (c == ',' .and. lev == 1) then
                args = [args, string_t(t(start:i - 1))]
                start = i + 1
            end if
            i = i + 1
        end do
        call die(cur_line, k, 'unterminated argument list invoking macro "'//name//'" (its arguments must be '// &
                 'on one line)', EXIT_SOURCE_ERROR)
    end subroutine split_args

    !> The body of macro m with its parameters replaced by args (as written).
    function substitute(m, args) result(r)
        type(macro_t), intent(in) :: m
        type(string_t), intent(in) :: args(:)
        character(:), allocatable :: r, name, va
        integer :: i, j, n, p, nargs
        nargs = size(args)
        if (m%np == 0 .and. nargs == 1) then
            if (len_trim(args(1)%s) == 0) nargs = 0
        end if
        if (m%variadic) then
            if (nargs < m%np - 1) call die(cur_line, 1, 'macro "'//m%name//'" requires at least '// &
                                           int_str(int(m%np - 1, i8))//' arguments, but only '// &
                                           int_str(int(nargs, i8))//' given', EXIT_SOURCE_ERROR)
        else if (nargs < m%np) then
            call die(cur_line, 1, 'macro "'//m%name//'" requires '//int_str(int(m%np, i8))//' arguments, but only '// &
                     int_str(int(nargs, i8))//' given', EXIT_SOURCE_ERROR)
        else if (nargs > m%np) then
            call die(cur_line, 1, 'macro "'//m%name//'" passed '//int_str(int(nargs, i8))//' arguments, but takes '// &
                     'just '//int_str(int(m%np, i8)), EXIT_SOURCE_ERROR)
        end if
        r = ''
        n = len(m%body)
        i = 1
        do while (i <= n)
            if (.not. ident_char(m%body(i:i))) then
                r = r//m%body(i:i)
                i = i + 1
                cycle
            end if
            j = i
            do while (j <= n)
                if (.not. ident_char(m%body(j:j))) exit
                j = j + 1
            end do
            name = m%body(i:j - 1)
            i = j
            do p = 1, m%np
                if (m%params(p)%s == name) exit
            end do
            if (p > m%np) then
                r = r//name
            else if (m%variadic .and. p == m%np) then
                va = ''
                do j = p, nargs
                    va = va//args(j)%s
                    if (j < nargs) va = va//','
                end do
                r = r//va
            else
                r = r//args(p)%s
            end if
        end do
    end function substitute

    !> The value of the expression of #if or #elif.
    integer(i8) function eval_if(text, col) result(v)
        character(*), intent(in) :: text
        integer, intent(in) :: col
        character(:), allocatable :: s
        integer :: pos, quiet
        s = expand(resolve_defined(text), ' ')
        pos = 1
        quiet = 0
        v = cond()
        call blanks()
        if (pos <= len(s)) call die(cur_line, col, 'unexpected "'//s(pos:)//'" in #if expression', EXIT_SOURCE_ERROR)
    contains
        !> "defined NAME" and "defined(NAME)" become 1 or 0, before the
        !> macros are replaced.
        function resolve_defined(t) result(r)
            character(*), intent(in) :: t
            character(:), allocatable :: r, name
            integer :: i, j, k
            logical :: paren
            r = ''
            i = 1
            do while (i <= len(t))
                if (.not. ident_char(t(i:i))) then
                    r = r//t(i:i)
                    i = i + 1
                    cycle
                end if
                j = i
                do while (j <= len(t))
                    if (.not. ident_char(t(j:j))) exit
                    j = j + 1
                end do
                if (t(i:j - 1) /= 'defined') then
                    r = r//t(i:j - 1)
                    i = j
                    cycle
                end if
                k = j
                do while (k <= len(t))
                    if (t(k:k) /= ' ') exit
                    k = k + 1
                end do
                paren = .false.
                if (k <= len(t)) paren = t(k:k) == '('
                if (paren) k = k + 1
                do while (k <= len(t))
                    if (t(k:k) /= ' ') exit
                    k = k + 1
                end do
                j = k
                do while (j <= len(t))
                    if (.not. ident_char(t(j:j))) exit
                    j = j + 1
                end do
                name = t(k:j - 1)
                if (len(name) == 0) call die(cur_line, col, 'operator "defined" requires an identifier', &
                                             EXIT_SOURCE_ERROR)
                if (paren) then
                    do while (j <= len(t))
                        if (t(j:j) /= ' ') exit
                        j = j + 1
                    end do
                    if (j > len(t)) call die(cur_line, col, 'missing ")" after "defined"', EXIT_SOURCE_ERROR)
                    if (t(j:j) /= ')') call die(cur_line, col, 'missing ")" after "defined"', EXIT_SOURCE_ERROR)
                    j = j + 1
                end if
                r = r//merge(' 1 ', ' 0 ', is_defined(name))
                i = j
            end do
        end function resolve_defined

        subroutine blanks()
            do while (pos <= len(s))
                if (s(pos:pos) /= ' ' .and. s(pos:pos) /= achar(9)) exit
                pos = pos + 1
            end do
        end subroutine blanks

        recursive integer(i8) function cond() result(x)
            integer(i8) :: a, b
            x = binary(1)
            call blanks()
            if (pos > len(s)) return
            if (s(pos:pos) /= '?') return
            pos = pos + 1
            if (x == 0) quiet = quiet + 1
            a = cond()
            if (x == 0) quiet = quiet - 1
            call blanks()
            if (pos > len(s)) call die(cur_line, col, 'expected ":" in #if expression', EXIT_SOURCE_ERROR)
            if (s(pos:pos) /= ':') call die(cur_line, col, 'expected ":" in #if expression', EXIT_SOURCE_ERROR)
            pos = pos + 1
            if (x /= 0) quiet = quiet + 1
            b = cond()
            if (x /= 0) quiet = quiet - 1
            x = merge(a, b, x /= 0)
        end function cond

        !> The operator of precedence level lev (1 ||, ..., 10 * / %) at pos.
        function op_at(lev) result(op)
            integer, intent(in) :: lev
            character(:), allocatable :: op
            character(2) :: c2
            character(1) :: c
            op = ''
            call blanks()
            if (pos > len(s)) return
            c = s(pos:pos)
            c2 = c
            if (pos < len(s)) c2 = s(pos:pos + 1)
            select case (lev)
            case (1)
                if (c2 == '||') op = '||'
            case (2)
                if (c2 == '&&') op = '&&'
            case (3)
                if (c == '|' .and. c2 /= '||') op = '|'
            case (4)
                if (c == '^') op = '^'
            case (5)
                if (c == '&' .and. c2 /= '&&') op = '&'
            case (6)
                if (c2 == '==' .or. c2 == '!=') op = c2
            case (7)
                if (c2 == '<=' .or. c2 == '>=') then
                    op = c2
                else if ((c == '<' .or. c == '>') .and. c2 /= '<<' .and. c2 /= '>>') then
                    op = c
                end if
            case (8)
                if (c2 == '<<' .or. c2 == '>>') op = c2
            case (9)
                if (c == '+' .or. c == '-') op = c
            case (10)
                if (c == '*' .or. c == '/' .or. c == '%') op = c
            end select
        end function op_at

        !> For eval_if: the binary operations of precedence level lev and higher,
        !> as C orders them (1 ||, 2 &&, 3 |, 4 ^, 5 &, 6 == !=, 7 < <= > >=,
        !> 8 << >>, 9 + -, 10 * / %), left to right, in INTEGER(8); && and ||
        !> do not evaluate their right operand when the left decides.
        recursive integer(i8) function binary(lev) result(x)
            integer, intent(in) :: lev
            character(:), allocatable :: op
            integer(i8) :: y
            logical :: short
            if (lev > 10) then
                x = unary()
                return
            end if
            x = binary(lev + 1)
            do
                op = op_at(lev)
                if (len(op) == 0) exit
                pos = pos + len(op)
                short = (op == '&&' .and. x == 0) .or. (op == '||' .and. x /= 0)
                if (short) quiet = quiet + 1
                y = binary(lev + 1)
                if (short) quiet = quiet - 1
                select case (op)
                case ('||'); x = merge(1_i8, 0_i8, x /= 0 .or. y /= 0)
                case ('&&'); x = merge(1_i8, 0_i8, x /= 0 .and. y /= 0)
                case ('|'); x = ior(x, y)
                case ('^'); x = ieor(x, y)
                case ('&'); x = iand(x, y)
                case ('=='); x = merge(1_i8, 0_i8, x == y)
                case ('!='); x = merge(1_i8, 0_i8, x /= y)
                case ('<'); x = merge(1_i8, 0_i8, x < y)
                case ('>'); x = merge(1_i8, 0_i8, x > y)
                case ('<='); x = merge(1_i8, 0_i8, x <= y)
                case ('>='); x = merge(1_i8, 0_i8, x >= y)
                case ('<<'); x = shifta(shiftl(x, int(y)), 0)
                case ('>>'); x = shifta(x, int(y))
                case ('+'); x = x + y
                case ('-'); x = x - y
                case ('*'); x = x*y
                case default
                    if (y == 0) then
                        if (quiet == 0) call die(cur_line, col, 'division by zero in #if', EXIT_SOURCE_ERROR)
                        x = 0
                    else if (op == '/') then
                        x = x/y
                    else
                        x = mod(x, y)
                    end if
                end select
            end do
        end function binary

        !> For eval_if: a unary operation (!, ~, -, +), a parenthesized expression,
        !> a character constant, a number, or a name (0 when it is not a macro).
        recursive integer(i8) function unary() result(x)
            character(1) :: c
            integer :: j
            call blanks()
            if (pos > len(s)) call die(cur_line, col, '#if expression ends too soon', EXIT_SOURCE_ERROR)
            c = s(pos:pos)
            select case (c)
            case ('!')
                pos = pos + 1
                x = merge(1_i8, 0_i8, unary() == 0)
            case ('~')
                pos = pos + 1
                x = not(unary())
            case ('-')
                pos = pos + 1
                x = -unary()
            case ('+')
                pos = pos + 1
                x = unary()
            case ('(')
                pos = pos + 1
                x = cond()
                call blanks()
                if (pos > len(s)) call die(cur_line, col, 'missing ")" in #if expression', EXIT_SOURCE_ERROR)
                if (s(pos:pos) /= ')') call die(cur_line, col, 'missing ")" in #if expression', EXIT_SOURCE_ERROR)
                pos = pos + 1
            case ("'")
                ! A character constant, 'a'.
                if (pos + 2 > len(s)) call die(cur_line, col, 'bad character constant in #if', EXIT_SOURCE_ERROR)
                x = ichar(s(pos + 1:pos + 1))
                pos = pos + 3
            case default
                if (.not. ident_char(c)) call die(cur_line, col, 'unexpected "'//s(pos:)//'" in #if expression', &
                                                  EXIT_SOURCE_ERROR)
                j = pos
                do while (j <= len(s))
                    if (.not. ident_char(s(j:j))) exit
                    j = j + 1
                end do
                if (index('0123456789', c) > 0) then
                    x = number(s(pos:j - 1))
                else
                    ! (A name that is not a macro is 0.)
                    x = 0
                end if
                pos = j
            end select
        end function unary

        integer(i8) function number(t) result(x)
            character(*), intent(in) :: t
            integer :: i, base, d, last
            last = len(t)
            do while (last > 1)
                if (index('uUlL', t(last:last)) == 0) exit
                last = last - 1
            end do
            base = 10
            i = 1
            if (last >= 2 .and. t(1:1) == '0') then
                if (t(2:2) == 'x' .or. t(2:2) == 'X') then
                    base = 16
                    i = 3
                else
                    base = 8
                    i = 2
                end if
            end if
            x = 0
            do while (i <= last)
                d = index('0123456789abcdef', lower(t(i:i))) - 1
                if (d < 0 .or. d >= base) call die(cur_line, col, 'invalid number "'//t//'" in #if', &
                                                   EXIT_SOURCE_ERROR)
                x = x*base + d
                i = i + 1
            end do
        end function number
    end function eval_if

    function c_escaped(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: i
        r = ''
        do i = 1, len(t)
            if (t(i:i) == '\' .or. t(i:i) == '"') r = r//'\'
            r = r//t(i:i)
        end do
    end function c_escaped

    function date_text() result(r)
        character(:), allocatable :: r
        character(3), parameter :: months(12) = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', &
                                                 'Oct', 'Nov', 'Dec']
        integer :: v(8)
        character(11) :: buf
        call date_and_time(values=v)
        write (buf, '(a3, 1x, i2, 1x, i4)') months(v(2)), v(3), v(1)
        r = buf
    end function date_text

    function time_text() result(r)
        character(:), allocatable :: r
        integer :: v(8)
        character(8) :: buf
        call date_and_time(values=v)
        write (buf, '(i2.2, ":", i2.2, ":", i2.2)') v(5), v(6), v(7)
        r = buf
    end function time_text

end module sf_preproc
