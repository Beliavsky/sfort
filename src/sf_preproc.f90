! SPDX-License-Identifier: MIT
!> The C preprocessor, as gfortran runs it (cpp in traditional mode) for .F90
!> files and with -cpp: #define and #undef (object-like and function-like
!> macros), #if, #ifdef, #ifndef, #elif, #elifdef, #elifndef, #else and
!> #endif, #include, #error and #warning. The driver gives it one line at a
!> time; a directive, and a line that is not compiled, become blank lines, so
!> that line numbers stay those of the file. Macros are replaced outside
!> strings (in comments too, as cpp does; a quote in a comment starts a
!> string that runs to the end of the line).
!>
!> With -std=f2028 (cpp_set_mode), the preprocessor of the Fortran 2028
!> draft (J3 papers 25-142r2 and 25-176r3) instead, in free form: macros
!> are replaced as C 2023 does it, on tokens with hide sets (so that a
!> replacement is rescanned with the rest of the line, and a macro is not
!> replaced within its own replacement), with the # and ## operators,
!> variadic macros (__VA_ARGS__, __VA_OPT__) and Fortran's differences: #
!> makes a Fortran string (" doubled); commas within [ ] and { } do not
!> separate arguments; a macro call may continue on lines continued with
!> "&", its comments removed; macros are replaced in comments, where quotes
!> are not strings. A redefinition that differs, and #undef of a predefined
!> macro, are errors; __STDF__ is 1; >> shifts logically; character
!> constants are not allowed in #if. Fixed form, which the standard leaves
!> to the processor, keeps gfortran's way.
module sf_preproc
    use sf_base
    implicit none
    private
    public :: cpp_reset, cpp_define, cpp_undef, cpp_line, cpp_begin_file, cpp_end_file, cpp_set_mode, cpp_set_form

    type :: string_t
        character(:), allocatable :: s
    end type string_t

    !> A preprocessing token (-std=f2028): its kind (TK_), text, the white
    !> space before it, the names of the macros it must not be replaced by
    !> (its hide set, " A B "), and whether it is in a Fortran comment.
    !> (TK_PLACE: a placemarker, an empty argument next to ##; TK_PASTE: the ##
    !> operator of a replacement list.)
    integer, parameter :: TK_ID = 1, TK_NUM = 2, TK_STR = 3, TK_PUNCT = 4, TK_PLACE = 5, TK_PASTE = 6
    type :: tok_t
        integer :: kind = TK_PUNCT
        character(:), allocatable :: text, pre, hide
        logical :: cmt = .false.
    end type tok_t

    !> The arguments of a macro call.
    type :: arg_t
        type(tok_t), allocatable :: t(:)
    end type arg_t

    type :: macro_t
        character(:), allocatable :: name, body
        !> The parameters (np of them; -1 for an object-like macro), and
        !> whether the last is ... (__VA_ARGS__).
        integer :: np = -1
        type(string_t), allocatable :: params(:)
        logical :: variadic = .false.
        !> -std=f2028: the body as tokens.
        type(tok_t), allocatable :: btoks(:)
    end type macro_t

    !> -std=f2028 (the Fortran 2028 preprocessor), and whether the file is in
    !> fixed form (which keeps gfortran's way).
    logical :: fpp = .false., fixed = .false.
    !> -std=f2028: a macro call whose arguments continue on the next line
    !> (with "&"): the text so far.
    character(:), allocatable :: joining
    !> The characters of a name.
    character(*), parameter :: IDENT_CHARS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'
    !> -std=f2028: the predefined macros, which cannot be undefined.
    character(*), parameter :: PREDEFINED = ' __LINE__ __FILE__ __DATE__ __TIME__ __STDF__ '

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
        if (allocated(joining)) deallocate (joining)
        if (.not. allocated(macros)) allocate (macros(64))
        call cpp_define('__GFORTRAN__')
        call cpp_define('_LANGUAGE_FORTRAN')
        call cpp_define('__SFORT__')
        if (fpp) call cpp_define('__STDF__')
    end subroutine cpp_reset

    !> -std=f2028: the Fortran 2028 preprocessor (see the module's comment).
    subroutine cpp_set_mode(on)
        logical, intent(in) :: on
        fpp = on
    end subroutine cpp_set_mode

    !> Whether the file being read is in fixed form.
    subroutine cpp_set_form(fixed_form)
        logical, intent(in) :: fixed_form
        fixed = fixed_form
    end subroutine cpp_set_form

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
        if (allocated(joining)) then
            deallocate (joining)
            call die(cur_line, 1, 'unterminated argument list of a macro call at the end of the file', &
                     EXIT_SOURCE_ERROR)
        end if
        if (depth > d) call die(cond_line(depth), cond_col(depth), 'unterminated #'//trim(cond_kind(depth)), &
                                EXIT_SOURCE_ERROR)
    end subroutine cpp_end_file

    !> Line s, line local of file fname (line of the whole source, for
    !> errors): out is what is compiled; inc the file a #include names ('' for
    !> none), which the driver reads in its place. A #line directive gives
    !> lnum, the number of the next line, and lfile, the file's name ('' to
    !> keep it); else lnum is 0.
    subroutine cpp_line(s, line, local, fname, out, inc, lnum, lfile)
        character(*), intent(in) :: s, fname
        integer, intent(in) :: line, local
        character(:), allocatable, intent(out) :: out, inc
        integer, intent(out), optional :: lnum
        character(:), allocatable, intent(out), optional :: lfile
        character(:), allocatable :: t, lf
        integer :: k, ln
        logical :: more
        cur_line = line
        cur_local = local
        cur_file = fname
        out = ''
        inc = ''
        ln = 0
        lf = ''
        if (present(lnum)) lnum = 0
        if (present(lfile)) lfile = ''
        if (allocated(joining)) then
            ! (A macro call continued from the line before: this line's text,
            ! after its "&", joins it; a comment line is left out.)
            k = verify(s, ' '//achar(9))
            if (k == 0) return
            if (s(k:k) == '!') return
            if (s(k:k) == '#') call die(line, k, 'a directive cannot be in the arguments of a macro call', &
                                        EXIT_SOURCE_ERROR)
            if (s(k:k) == '&') then
                t = joining//s(k + 1:)
            else
                t = joining//s
            end if
            deallocate (joining)
        else if (allocated(pending)) then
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
            if (skipping()) return
            if (fpp .and. .not. fixed) then
                call fpp_line(t, out, more)
                if (more) then
                    ! (The arguments continue on the next line, after "&".)
                    lf = trim(without_comment(t))
                    if (len(lf) == 0) call die(line, 1, 'unterminated argument list of a macro call', &
                                               EXIT_SOURCE_ERROR)
                    if (lf(len(lf):len(lf)) /= '&') call die(line, 1, 'the arguments of a macro call continue '// &
                                                             'on the next line without "&"', EXIT_SOURCE_ERROR)
                    joining = lf(1:len(lf) - 1)
                    out = ''
                end if
            else
                out = expand(t, ' ')
            end if
            return
        end if
        if (t(len(t):len(t)) == '\') then
            pending = t(1:len(t) - 1)
            return
        end if
        t = without_c_comments(t)
        call directive(t, k + 1, inc, ln, lf)
        if (present(lnum)) lnum = ln
        if (present(lfile)) lfile = lf
    end subroutine cpp_line

    !> Free-form line t (-std=f2028) with its macros replaced; more when a
    !> macro call's arguments do not end on the line.
    subroutine fpp_line(t, out, more)
        character(*), intent(in) :: t
        character(:), allocatable, intent(out) :: out
        logical, intent(out) :: more
        type(tok_t), allocatable :: ts(:), rs(:)
        ts = tokenize(t, .false.)
        call fexpand(ts, rs, more)
        out = ''
        if (more) return
        out = detok(rs)
    end subroutine fpp_line

    !> Line t without its Fortran comment ("!" outside strings on).
    function without_comment(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: i, q
        character(1) :: c
        i = 1
        do while (i <= len(t))
            c = t(i:i)
            if (c == '"' .or. c == "'") then
                q = index(t(i + 1:), c)
                if (q == 0) exit
                i = i + q + 1
                cycle
            end if
            if (c == '!') then
                r = t(1:i - 1)
                return
            end if
            i = i + 1
        end do
        r = t
    end function without_comment

    !> Directive line t without its C comments, /* ... */ (as a blank with
    !> -std=f2028; as nothing in gfortran's traditional mode).
    function without_c_comments(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: i, q
        character(1) :: c
        r = ''
        i = 1
        do while (i <= len(t))
            c = t(i:i)
            if (c == '"' .or. c == "'") then
                q = index(t(i + 1:), c)
                if (q == 0) then
                    r = r//t(i:)
                    return
                end if
                r = r//t(i:i + q)
                i = i + q + 1
                cycle
            end if
            if (i < len(t)) then
                if (t(i:i + 1) == '/*') then
                    q = index(t(i + 2:), '*/')
                    if (q == 0) call die(cur_line, i, 'unterminated comment', EXIT_SOURCE_ERROR)
                    if (fpp) r = r//' '
                    i = i + q + 3
                    cycle
                end if
            end if
            r = r//c
            i = i + 1
        end do
    end function without_c_comments

    logical function skipping()
        skipping = .false.
        if (depth > 0) skipping = cond_state(depth) /= 1
    end function skipping

    !> The directive in t, whose name starts at or after column p.
    subroutine directive(t, p, inc, lnum, lfile)
        character(*), intent(in) :: t
        integer, intent(in) :: p
        character(:), allocatable, intent(inout) :: inc
        integer, intent(inout) :: lnum
        character(:), allocatable, intent(inout) :: lfile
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
                if (fpp .and. index(PREDEFINED, ' '//macro_name(rest, col)//' ') > 0) &
                    call die(cur_line, col, 'the predefined macro "'//macro_name(rest, col)//'" cannot be '// &
                             'undefined', EXIT_SOURCE_ERROR)
                call cpp_undef(macro_name(rest, col))
            case ('include')
                ! (#include MACRO: the name its replacement gives.)
                if (len(rest) > 0) then
                    if (rest(1:1) /= '"' .and. rest(1:1) /= '<') rest = trim(adjustl(expand_text(rest)))
                end if
                inc = include_name(rest, col)
            case ('line')
                call line_directive(rest, col, lnum, lfile)
            case ('error')
                call die(cur_line, col, '#error '//rest, EXIT_SOURCE_ERROR)
            case ('warning')
                call warn(cur_line, col, '#warning '//rest)
            case ('pragma')
                ! (Ignored, as an unknown #pragma must be.)
                if (fpp) then
                    if (len(rest) == 0) call die(cur_line, col, '#pragma requires a token list', EXIT_SOURCE_ERROR)
                    if (rest(1:min(4, len(rest))) == 'STDF') then
                        if (len(rest) == 4) then
                            call die(cur_line, col, '#pragma STDF is reserved', EXIT_SOURCE_ERROR)
                        else if (.not. ident_char(rest(5:5))) then
                            call die(cur_line, col, '#pragma STDF is reserved', EXIT_SOURCE_ERROR)
                        end if
                    end if
                end if
            case ('', 'ident')
                ! (A null directive; #ident is ignored.)
            case default
                ! (A line marker, # 12 "file", as fypp writes, is ignored.)
                if (verify(name, '0123456789') == 0) return
                call die(cur_line, col, 'invalid preprocessing directive #'//name, EXIT_SOURCE_ERROR)
            end select
        end select
    end subroutine directive

    !> #line N or #line N "file": the next line is line N (1 to 2147483647)
    !> of the file.
    subroutine line_directive(rest, col, lnum, lfile)
        character(*), intent(in) :: rest
        integer, intent(in) :: col
        integer, intent(inout) :: lnum
        character(:), allocatable, intent(inout) :: lfile
        character(:), allocatable :: r
        integer :: j, k
        integer(i8) :: v
        r = rest
        if (len(r) > 0) then
            if (verify(r(1:1), '0123456789') /= 0) r = trim(adjustl(expand_text(r)))
        end if
        j = verify(r//' ', '0123456789')
        if (j == 1) call die(cur_line, col, '#line requires a positive line number', EXIT_SOURCE_ERROR)
        if (j > 11) call die(cur_line, col, 'the line number of #line is more than 2147483647', EXIT_SOURCE_ERROR)
        read (r(1:j - 1), *) v
        if (v == 0) call die(cur_line, col, '#line requires a positive line number', EXIT_SOURCE_ERROR)
        if (v > 2147483647_i8) call die(cur_line, col, 'the line number of #line is more than 2147483647', &
                                        EXIT_SOURCE_ERROR)
        lnum = int(v)
        r = trim(adjustl(r(j:)))
        if (len(r) == 0) return
        k = 0
        if (r(1:1) == '"') k = index(r(2:), '"')
        if (k == 0 .or. k + 1 /= len(r)) call die(cur_line, col, 'invalid filename "'//r//'" in #line', &
                                                  EXIT_SOURCE_ERROR)
        lfile = r(2:k)
    end subroutine line_directive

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
        integer :: j, k, q, old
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
        if (fpp .and. line > 0 .and. index(PREDEFINED, ' '//m%name//' ') > 0) &
            call die(line, col, 'the predefined macro "'//m%name//'" cannot be redefined', EXIT_SOURCE_ERROR)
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
                        if (.not. fpp) call die(line, col, 'variadic macros (...) are not supported: gfortran''s '// &
                                                'preprocessor (cpp in traditional mode) has none', EXIT_SOURCE_ERROR)
                        if (q <= len(plist)) call die(line, col, '"..." must be the last parameter of macro "'// &
                                                      m%name//'"', EXIT_SOURCE_ERROR)
                        p = '__VA_ARGS__'
                        m%variadic = .true.
                    else if (len(p) == 0) then
                        call die(line, col, 'a parameter of macro "'//m%name//'" is missing', EXIT_SOURCE_ERROR)
                    else if (fpp) then
                        if (verify(p(1:1), '0123456789') == 0 .or. verify(p, IDENT_CHARS) > 0) &
                            call die(line, col, 'invalid parameter "'//p//'" of macro "'//m%name//'"', &
                                     EXIT_SOURCE_ERROR)
                        if (p == '__VA_ARGS__') call die(line, col, '__VA_ARGS__ cannot be a parameter name', &
                                                         EXIT_SOURCE_ERROR)
                    end if
                    if (fpp) then
                        do k = 1, size(m%params)
                            if (m%params(k)%s == p) call die(line, col, 'duplicate parameter "'//p// &
                                                             '" of macro "'//m%name//'"', EXIT_SOURCE_ERROR)
                        end do
                    end if
                    m%params = [m%params, string_t(p)]
                    m%np = m%np + 1
                    if (q > len(plist)) exit
                    plist = plist(q + 1:)
                    if (len_trim(plist) == 0) call die(line, col, 'a parameter of macro "'//m%name//'" is missing', &
                                                       EXIT_SOURCE_ERROR)
                end do
            else if (fpp .and. t(j:j) /= ' ' .and. t(j:j) /= achar(9)) then
                call die(line, col, 'white space is required after the macro name "'//m%name//'"', &
                         EXIT_SOURCE_ERROR)
            end if
        end if
        m%body = trim(adjustl(t(j:)))
        if (fpp) call check_body(m, line, col)
        old = find_macro(m%name)
        if (fpp .and. line > 0 .and. old > 0) then
            if (.not. same_definition(macros(old), m)) call die(line, col, 'macro "'//m%name//'" redefined '// &
                                                                 'differently', EXIT_SOURCE_ERROR)
        end if
        call cpp_undef(m%name)
        if (nmacros == size(macros)) then
            allocate (tmp(2*nmacros))
            tmp(1:nmacros) = macros(1:nmacros)
            call move_alloc(tmp, macros)
        end if
        nmacros = nmacros + 1
        macros(nmacros) = m
    end subroutine define_text

    !> -std=f2028: macro m's body as tokens, checked: ## is not first or
    !> last; # in a function-like macro is followed by a parameter;
    !> __VA_ARGS__ and __VA_OPT__ are only in a variadic macro.
    subroutine check_body(m, line, col)
        type(macro_t), intent(inout) :: m
        integer, intent(in) :: line, col
        integer :: k, n
        m%btoks = tokenize(m%body, .true.)
        n = size(m%btoks)
        if (n == 0) return
        m%btoks(1)%pre = ''
        if (m%btoks(1)%text == '##' .or. m%btoks(n)%text == '##') &
            call die(line, col, '"##" cannot be at either end of a macro''s replacement list', EXIT_SOURCE_ERROR)
        do k = 1, n
            if (m%btoks(k)%kind == TK_ID .and. .not. m%variadic) then
                if (m%btoks(k)%text == '__VA_ARGS__' .or. m%btoks(k)%text == '__VA_OPT__') &
                    call die(line, col, m%btoks(k)%text//' can only be in a variadic macro', EXIT_SOURCE_ERROR)
            end if
            if (m%btoks(k)%kind == TK_ID .and. m%btoks(k)%text == '__VA_OPT__') call va_opt_ends(k)
            if (m%np < 0 .or. m%btoks(k)%text /= '#' .or. m%btoks(k)%kind /= TK_PUNCT) cycle
            if (k == n) call die(line, col, '"#" is not followed by a macro parameter', EXIT_SOURCE_ERROR)
            if (param_of(m, m%btoks(k + 1)) == 0) call die(line, col, '"#" is not followed by a macro parameter', &
                                                           EXIT_SOURCE_ERROR)
        end do
    contains
        !> __VA_OPT__ at body token k is followed by "(", a matching ")",
        !> and no __VA_OPT__ between them.
        subroutine va_opt_ends(k)
            integer, intent(in) :: k
            integer :: q, lev
            if (k == n) call die(line, col, '__VA_OPT__ must be followed by "("', EXIT_SOURCE_ERROR)
            if (m%btoks(k + 1)%text /= '(') call die(line, col, '__VA_OPT__ must be followed by "("', &
                                                     EXIT_SOURCE_ERROR)
            lev = 0
            do q = k + 1, n
                if (m%btoks(q)%text == '__VA_OPT__') call die(line, col, '__VA_OPT__ cannot be nested', &
                                                              EXIT_SOURCE_ERROR)
                if (m%btoks(q)%kind /= TK_PUNCT) cycle
                if (m%btoks(q)%text == '(') lev = lev + 1
                if (m%btoks(q)%text == ')') lev = lev - 1
                if (lev == 0) return
            end do
            call die(line, col, 'unterminated __VA_OPT__', EXIT_SOURCE_ERROR)
        end subroutine va_opt_ends
    end subroutine check_body

    !> Whether a and b are the same definition: kind, parameters, and
    !> replacement list (white space counting as one blank).
    logical function same_definition(a, b) result(yes)
        type(macro_t), intent(in) :: a, b
        integer :: k
        yes = a%np == b%np .and. (a%variadic .eqv. b%variadic) .and. squeezed(a%body) == squeezed(b%body)
        if (.not. yes .or. a%np <= 0) return
        do k = 1, a%np
            if (a%params(k)%s /= b%params(k)%s) yes = .false.
        end do
    end function same_definition

    !> s with each run of blanks and tabs as one blank.
    function squeezed(s) result(r)
        character(*), intent(in) :: s
        character(:), allocatable :: r
        integer :: i
        logical :: gap
        r = ''
        gap = .false.
        do i = 1, len(s)
            if (s(i:i) == ' ' .or. s(i:i) == achar(9)) then
                gap = .true.
            else
                if (gap .and. len(r) > 0) r = r//' '
                gap = .false.
                r = r//s(i:i)
            end if
        end do
    end function squeezed

    !> The number of the parameter of macro m that token tk is (an
    !> identifier), else 0.
    integer function param_of(m, tk) result(p)
        type(macro_t), intent(in) :: m
        type(tok_t), intent(in) :: tk
        p = 0
        if (tk%kind /= TK_ID .or. m%np <= 0) return
        do p = 1, m%np
            if (m%params(p)%s == tk%text) return
        end do
        p = 0
    end function param_of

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
                    r = r//int_str(int(cur_local, kind=i8))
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

    !> -std=f2028: the macros of text s replaced (in #if, #include and #line);
    !> otherwise gfortran's way.
    function expand_text(s) result(r)
        character(*), intent(in) :: s
        character(:), allocatable :: r
        type(tok_t), allocatable :: rs(:)
        logical :: more
        if (.not. fpp) then
            r = expand(s, ' ')
            return
        end if
        call fexpand(tokenize(s, .true.), rs, more)
        if (more) call die(cur_line, 1, 'unterminated argument list of a macro call in a directive', &
                           EXIT_SOURCE_ERROR)
        r = detok(rs)
    end function expand_text

    !> The preprocessing tokens of t (-std=f2028): identifiers, numbers
    !> (1.5e-3_dp, but not the 1 of 1.eq.), character literals ('' or ""
    !> doubling the quote; one not closed runs to the end of the line), ## and
    !> single characters. On a source line (body false), "!" outside a
    !> literal starts a comment, in which quotes are plain characters.
    function tokenize(t, body) result(ts)
        character(*), intent(in) :: t
        logical, intent(in) :: body
        type(tok_t), allocatable :: ts(:)
        type(tok_t), allocatable :: tmp(:)
        integer :: i, j, n, nt
        logical :: cmt
        character(1) :: c
        allocate (tmp(len(t) + 1))
        nt = 0
        n = len(t)
        i = 1
        cmt = .false.
        do
            j = i
            do while (j <= n)
                if (t(j:j) /= ' ' .and. t(j:j) /= achar(9)) exit
                j = j + 1
            end do
            if (j > n) exit
            nt = nt + 1
            tmp(nt)%pre = t(i:j - 1)
            tmp(nt)%hide = ' '
            i = j
            c = t(i:i)
            if (c == '!' .and. .not. body) cmt = .true.
            tmp(nt)%cmt = cmt
            if (index('0123456789', c) > 0 .or. (c == '.' .and. digit_at(i + 1))) then
                j = number_end(i)
                tmp(nt)%kind = TK_NUM
            else if (ident_char(c)) then
                j = i
                do while (j <= n)
                    if (.not. ident_char(t(j:j))) exit
                    j = j + 1
                end do
                tmp(nt)%kind = TK_ID
            else if ((c == '"' .or. c == "'") .and. .not. cmt) then
                j = i + 1
                do while (j <= n)
                    if (t(j:j) == c) then
                        if (j == n) exit
                        if (t(j + 1:j + 1) /= c) exit
                        j = j + 1
                    end if
                    j = j + 1
                end do
                j = min(j, n) + 1
                tmp(nt)%kind = TK_STR
            else if (c == '#' .and. i < n) then
                j = merge(i + 2, i + 1, t(i + 1:i + 1) == '#')
                tmp(nt)%kind = TK_PUNCT
            else
                j = i + 1
                tmp(nt)%kind = TK_PUNCT
            end if
            tmp(nt)%text = t(i:j - 1)
            i = j
        end do
        ts = tmp(1:nt)
    contains
        logical function digit_at(k)
            integer, intent(in) :: k
            digit_at = .false.
            if (k <= n) digit_at = index('0123456789', t(k:k)) > 0
        end function digit_at

        !> Where the number at t(k:) ends (the position after it).
        integer function number_end(k) result(e)
            integer, intent(in) :: k
            integer :: q
            logical :: dot, under
            dot = .false.
            under = .false.
            e = k
            do while (e <= n)
                if (t(e:e) == '.') then
                    if (dot) exit
                    ! (Not the "." of an operator, as in 1.eq.x.)
                    q = e + 1
                    do while (q <= n)
                        if (.not. (lower(t(q:q)) >= 'a' .and. lower(t(q:q)) <= 'z')) exit
                        q = q + 1
                    end do
                    if (q > e + 1 .and. q <= n) then
                        if (t(q:q) == '.') exit
                    end if
                    dot = .true.
                else if ((t(e:e) == '+' .or. t(e:e) == '-') .and. e > k .and. .not. under) then
                    if (index('eEdDqQ', t(e - 1:e - 1)) == 0) exit
                else if (.not. ident_char(t(e:e))) then
                    exit
                end if
                if (t(e:e) == '_') under = .true.
                e = e + 1
            end do
        end function number_end
    end function tokenize

    !> The text of tokens ts: each with the blanks before it (and one blank
    !> between two names or numbers that would otherwise join).
    function detok(ts) result(r)
        type(tok_t), intent(in) :: ts(:)
        character(:), allocatable :: r
        integer :: k, last
        r = ''
        last = 0
        do k = 1, size(ts)
            if (ts(k)%kind == TK_PLACE) cycle
            if (last > 0 .and. len(ts(k)%pre) == 0) then
                if ((ts(last)%kind == TK_ID .or. ts(last)%kind == TK_NUM) .and. &
                    (ts(k)%kind == TK_ID .or. ts(k)%kind == TK_NUM)) r = r//' '
            end if
            r = r//ts(k)%pre//ts(k)%text
            last = k
        end do
    end function detok

    !> Tokens ts with their macros replaced, each replacement rescanned with
    !> the tokens after it (C 2023, 6.10.5.4); a token is not replaced by a
    !> macro in its hide set, the macros whose replacement made it. more:
    !> a macro call's arguments do not end within ts.
    recursive subroutine fexpand(ts, rs, more)
        type(tok_t), intent(in) :: ts(:)
        type(tok_t), allocatable, intent(out) :: rs(:)
        logical, intent(out) :: more
        type(tok_t), allocatable :: work(:), repl(:)
        type(arg_t), allocatable :: args(:)
        type(arg_t) :: noargs(0)
        type(tok_t) :: tk
        integer :: i, m, close, nr
        work = ts
        allocate (rs(size(ts) + 16))
        nr = 0
        more = .false.
        i = 1
        do while (i <= size(work))
            tk = work(i)
            m = 0
            if (tk%kind == TK_ID) then
                if (index(tk%hide, ' '//tk%text//' ') == 0) m = find_macro(tk%text)
                if (m == 0 .and. index(tk%hide, ' '//tk%text//' ') == 0) call predefined_value(tk)
            end if
            if (m > 0) then
                if (macros(m)%np < 0) then
                    repl = replacement(macros(m), noargs, tk%hide//tk%text//' ', tk%pre, tk%cmt)
                    work = [work(1:i - 1), repl, work(i + 1:)]
                    cycle
                end if
                close = 0
                if (i < size(work)) then
                    if (work(i + 1)%kind == TK_PUNCT .and. work(i + 1)%text == '(') then
                        call gather(work, i + 1, args, close)
                        if (close == 0 .and. .not. tk%cmt) then
                            more = .true.
                            return
                        end if
                    end if
                end if
                if (close > 0) then
                    call count_args(macros(m), args)
                    repl = replacement(macros(m), args, hide_and(tk%hide, work(close)%hide)//tk%text//' ', &
                                       tk%pre, tk%cmt)
                    work = [work(1:i - 1), repl, work(close + 1:)]
                    cycle
                end if
            end if
            if (nr == size(rs)) rs = [rs, rs]
            nr = nr + 1
            rs(nr) = tk
            i = i + 1
        end do
        rs = rs(1:nr)
    end subroutine fexpand

    !> __LINE__, __FILE__, __DATE__ and __TIME__ (when not macros): tk
    !> becomes their value.
    subroutine predefined_value(tk)
        type(tok_t), intent(inout) :: tk
        select case (tk%text)
        case ('__LINE__')
            tk%text = int_str(int(cur_local, kind=i8))
            tk%kind = TK_NUM
        case ('__FILE__')
            tk%text = fortran_string(cur_file)
            tk%kind = TK_STR
        case ('__DATE__')
            tk%text = '"'//date_text()//'"'
            tk%kind = TK_STR
        case ('__TIME__')
            tk%text = '"'//time_text()//'"'
            tk%kind = TK_STR
        end select
    end subroutine predefined_value

    !> s as a Fortran character literal, in double quotes.
    function fortran_string(s) result(r)
        character(*), intent(in) :: s
        character(:), allocatable :: r
        integer :: i
        r = '"'
        do i = 1, len(s)
            r = r//s(i:i)
            if (s(i:i) == '"') r = r//'"'
        end do
        r = r//'"'
    end function fortran_string

    !> The names in both hide sets a and b.
    function hide_and(a, b) result(r)
        character(*), intent(in) :: a, b
        character(:), allocatable :: r
        integer :: i, j
        r = ' '
        i = 2
        do while (i < len(a))
            j = i + index(a(i:), ' ') - 1
            if (index(b, ' '//a(i:j - 1)//' ') > 0) r = r//a(i:j - 1)//' '
            i = j + 1
        end do
    end function hide_and

    !> The arguments of the macro call whose "(" is ws(k); close is where
    !> its ")" is, or 0 when ws ends first (or a comment begins). Commas
    !> within ( ), [ ] and { } do not separate arguments.
    subroutine gather(ws, k, args, close)
        type(tok_t), intent(in) :: ws(:)
        integer, intent(in) :: k
        type(arg_t), allocatable, intent(out) :: args(:)
        integer, intent(out) :: close
        integer :: i, lev, start
        allocate (args(0))
        close = 0
        lev = 0
        start = k + 1
        do i = k, size(ws)
            if (ws(i)%cmt) return
            if (ws(i)%kind /= TK_PUNCT) cycle
            select case (ws(i)%text)
            case ('(', '[', '{')
                lev = lev + 1
            case (')', ']', '}')
                lev = lev - 1
                if (lev == 0) then
                    args = [args, arg_t(ws(start:i - 1))]
                    close = i
                    return
                end if
            case (',')
                if (lev == 1) then
                    args = [args, arg_t(ws(start:i - 1))]
                    start = i + 1
                end if
            end select
        end do
    end subroutine gather

    !> The number of arguments of a call of macro m must match its
    !> parameters (one empty argument being none for a macro of none).
    subroutine count_args(m, args)
        type(macro_t), intent(in) :: m
        type(arg_t), allocatable, intent(inout) :: args(:)
        integer :: nargs
        nargs = size(args)
        if (m%np == 0 .and. nargs == 1) then
            if (size(args(1)%t) == 0) then
                deallocate (args)
                allocate (args(0))
                nargs = 0
            end if
        end if
        if (m%variadic) then
            if (nargs < m%np - 1) call die(cur_line, 1, 'macro "'//m%name//'" requires at least '// &
                                           int_str(int(m%np - 1, kind=i8))//' arguments, but only '// &
                                           int_str(int(nargs, kind=i8))//' given', EXIT_SOURCE_ERROR)
        else if (nargs < m%np) then
            call die(cur_line, 1, 'macro "'//m%name//'" requires '//int_str(int(m%np, kind=i8))//' arguments, but only '// &
                     int_str(int(nargs, kind=i8))//' given', EXIT_SOURCE_ERROR)
        else if (nargs > m%np) then
            call die(cur_line, 1, 'macro "'//m%name//'" passed '//int_str(int(nargs, kind=i8))//' arguments, but takes '// &
                     'just '//int_str(int(m%np, kind=i8)), EXIT_SOURCE_ERROR)
        end if
    end subroutine count_args

    !> The replacement of a call of macro m with arguments args: its body
    !> with the parameters replaced, then ## done; hs is added to each token's
    !> hide set, the first token gets the blanks pre of the macro's name, and
    !> all are in a comment when the call is (cmt).
    recursive function replacement(m, args, hs, pre, cmt) result(r)
        type(macro_t), intent(in) :: m
        type(arg_t), intent(in) :: args(:)
        character(*), intent(in) :: hs, pre
        logical, intent(in) :: cmt
        type(tok_t), allocatable :: r(:), s(:)
        integer :: k, n
        if (.not. allocated(m%btoks)) then
            allocate (r(0))
            return
        end if
        s = subst(m, args, 1, size(m%btoks))
        ! (## joins the tokens on either side; placemarkers then go.)
        allocate (r(size(s)))
        n = 0
        k = 1
        do while (k <= size(s))
            if (s(k)%kind == TK_PASTE .and. n > 0 .and. k < size(s)) then
                call paste(r(n), s(k + 1))
                k = k + 2
                cycle
            end if
            n = n + 1
            r(n) = s(k)
            k = k + 1
        end do
        s = pack(r(1:n), r(1:n)%kind /= TK_PLACE)
        r = s
        do k = 1, size(r)
            r(k)%hide = hide_or(r(k)%hide, hs)
            r(k)%cmt = cmt
        end do
        if (size(r) > 0) r(1)%pre = pre
    end function replacement

    !> a ## b: a becomes the token they make.
    subroutine paste(a, b)
        type(tok_t), intent(inout) :: a
        type(tok_t), intent(in) :: b
        type(tok_t), allocatable :: ts(:)
        if (b%kind == TK_PLACE) return
        if (a%kind == TK_PLACE) then
            a%kind = b%kind
            a%text = b%text
            return
        end if
        ts = tokenize(a%text//b%text, .true.)
        if (size(ts) /= 1) call die(cur_line, 1, 'pasting "'//a%text//'" and "'//b%text//'" does not give a '// &
                                    'valid preprocessing token', EXIT_SOURCE_ERROR)
        a%kind = ts(1)%kind
        a%text = ts(1)%text
        a%hide = hide_or(a%hide, b%hide)
    end subroutine paste

    !> The names in hide set a or b.
    function hide_or(a, b) result(r)
        character(*), intent(in) :: a, b
        character(:), allocatable :: r
        integer :: i, j
        r = a
        i = 2
        do while (i < len(b))
            j = i + index(b(i:), ' ') - 1
            if (index(r, ' '//b(i:j - 1)//' ') == 0) r = r//b(i:j - 1)//' '
            i = j + 1
        end do
    end function hide_or

    !> Tokens lo to hi of macro m's body with the parameters replaced by
    !> args: after #, the argument as a character literal; next to ##, the
    !> argument as written (a placemarker if empty); elsewhere, the argument
    !> with its macros replaced. __VA_OPT__(x) is x when the variable
    !> arguments are not empty. A ## of the body becomes a TK_PASTE token.
    recursive function subst(m, args, lo, hi) result(r)
        type(macro_t), intent(in) :: m
        type(arg_t), intent(in) :: args(:)
        integer, intent(in) :: lo, hi
        type(tok_t), allocatable :: r(:), a(:), e(:)
        type(tok_t) :: tk
        integer :: k, p, q, lev
        logical :: pasted, more
        allocate (r(0))
        k = lo
        do while (k <= hi)
            tk = m%btoks(k)
            if (tk%kind == TK_PUNCT .and. tk%text == '#' .and. m%np >= 0 .and. k < hi) then
                p = param_of(m, m%btoks(k + 1))
                if (p > 0) then
                    tk%kind = TK_STR
                    tk%text = stringized(arg_of(m, args, p))
                    r = [r, tk]
                    k = k + 2
                    cycle
                end if
            end if
            if (tk%kind == TK_PUNCT .and. tk%text == '##') then
                tk%kind = TK_PASTE
                r = [r, tk]
                k = k + 1
                cycle
            end if
            if (tk%kind == TK_ID .and. tk%text == '__VA_OPT__' .and. m%variadic) then
                q = k + 1
                if (q <= hi) then
                    if (m%btoks(q)%text /= '(') q = hi + 1
                end if
                if (q > hi) call die(cur_line, 1, '__VA_OPT__ must be followed by "("', EXIT_SOURCE_ERROR)
                lev = 0
                do q = k + 1, hi
                    if (m%btoks(q)%kind /= TK_PUNCT) cycle
                    if (m%btoks(q)%text == '(') lev = lev + 1
                    if (m%btoks(q)%text == ')') lev = lev - 1
                    if (lev == 0) exit
                end do
                if (q > hi) call die(cur_line, 1, 'unterminated __VA_OPT__', EXIT_SOURCE_ERROR)
                a = arg_of(m, args, m%np)
                call fexpand(a, e, more)
                if (size(e) > 0) then
                    a = subst(m, args, k + 2, q - 1)
                    if (size(a) > 0) a(1)%pre = tk%pre
                else
                    a = a(1:0)
                end if
                if (size(a) == 0) then
                    tk%kind = TK_PLACE
                    tk%text = ''
                    a = [tk]
                end if
                r = [r, a]
                k = q + 1
                cycle
            end if
            p = param_of(m, tk)
            if (p == 0) then
                r = [r, tk]
                k = k + 1
                cycle
            end if
            pasted = .false.
            if (k > lo) pasted = m%btoks(k - 1)%text == '##' .and. m%btoks(k - 1)%kind == TK_PUNCT
            if (k < hi) pasted = pasted .or. (m%btoks(k + 1)%text == '##' .and. m%btoks(k + 1)%kind == TK_PUNCT)
            a = arg_of(m, args, p)
            if (.not. pasted) then
                call fexpand(a, e, more)
                if (.not. more) a = e
            end if
            if (size(a) == 0) then
                tk%kind = TK_PLACE
                tk%text = ''
                a = [tk]
            else
                a(1)%pre = tk%pre
            end if
            r = [r, a]
            k = k + 1
        end do
    end function subst

    !> The tokens of the argument for parameter p of macro m: for the
    !> variable ones (__VA_ARGS__), all the arguments from p on, with their
    !> commas.
    function arg_of(m, args, p) result(a)
        type(macro_t), intent(in) :: m
        type(arg_t), intent(in) :: args(:)
        integer, intent(in) :: p
        type(tok_t), allocatable :: a(:)
        type(tok_t) :: comma
        integer :: j
        allocate (a(0))
        if (.not. (m%variadic .and. p == m%np)) then
            a = args(p)%t
            return
        end if
        comma%kind = TK_PUNCT
        comma%text = ','
        comma%pre = ''
        comma%hide = ' '
        do j = p, size(args)
            if (j > p) a = [a, comma]
            a = [a, args(j)%t]
        end do
    end function arg_of

    !> Tokens a as a character literal (#): blanks between them as one, each
    !> " doubled, in double quotes.
    function stringized(a) result(r)
        type(tok_t), intent(in) :: a(:)
        character(:), allocatable :: r, s
        integer :: k
        s = ''
        do k = 1, size(a)
            if (a(k)%kind == TK_PLACE) cycle
            if (len(s) > 0 .and. len(a(k)%pre) > 0) s = s//' '
            s = s//a(k)%text
        end do
        r = fortran_string(s)
    end function stringized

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
                                           int_str(int(m%np - 1, kind=i8))//' arguments, but only '// &
                                           int_str(int(nargs, kind=i8))//' given', EXIT_SOURCE_ERROR)
        else if (nargs < m%np) then
            call die(cur_line, 1, 'macro "'//m%name//'" requires '//int_str(int(m%np, kind=i8))//' arguments, but only '// &
                     int_str(int(nargs, kind=i8))//' given', EXIT_SOURCE_ERROR)
        else if (nargs > m%np) then
            call die(cur_line, 1, 'macro "'//m%name//'" passed '//int_str(int(nargs, kind=i8))//' arguments, but takes '// &
                     'just '//int_str(int(m%np, kind=i8)), EXIT_SOURCE_ERROR)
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
        s = expand_text(resolve_defined(text))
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
                case ('>>')
                    ! (-std=f2028: SHIFTR, a logical shift.)
                    if (fpp) then
                        x = shiftr(x, int(y))
                    else
                        x = shifta(x, int(y))
                    end if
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
                ! A character constant, 'a' (not with -std=f2028).
                if (fpp) call die(cur_line, col, 'a character constant is not allowed in #if', EXIT_SOURCE_ERROR)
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
