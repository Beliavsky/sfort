! SPDX-License-Identifier: MIT
!> `sfort --c-interfaces file.c`: a Fortran module of BIND(C) interfaces to
!> the C functions of a C source or header file, with BIND(C) derived types
!> for its structures and enumerators for its enumerations, for a program
!> that calls them (built with `sfort --compile main.f90 module.f90 file.c`).
!> The file is preprocessed with the C compiler (gcc -E), and only its own
!> declarations, not those of the headers it includes, are read. Where C
!> does not say enough (a pointer argument may be an array or one value the
!> function sets), the declaration chosen is marked with a comment that says
!> what to check; what has no interoperable Fortran equivalent (variadic
!> functions, unions, bit-fields) is left out with a comment saying why.
module sf_cinterfaces
    use sf_base, only: lower, int_str, i8, quit, EXIT_SOURCE_ERROR
    use sf_native, only: cache_dir, make_dir, get_env, windows, sep, show_file, process_tag
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    implicit none
    private
    public :: c_interfaces

    !> A piece of text: a token, an output line, a name.
    type :: str_t
        character(:), allocatable :: s
    end type str_t

    !> A C type as declared: its base type (normalized, as "unsigned long",
    !> "struct point", a typedef name resolved), the number of pointer
    !> levels (an array parameter counts as one), whether what the first
    !> level points to is const, an array size ("" for none or []), and a
    !> pointer to a function.
    type :: ctype_t
        character(:), allocatable :: base
        integer :: nptr = 0
        logical :: is_const = .false., funptr = .false.
        character(:), allocatable :: dims
    end type ctype_t

    !> A typedef of the file: its name and the type it stands for.
    type :: typedef_t
        character(:), allocatable :: name
        type(ctype_t) :: t
    end type typedef_t

    !> A structure of the file: its C names ("struct tag", a typedef name),
    !> its Fortran type name, its components as Fortran declarations, and
    !> why it cannot be a BIND(C) type ("" if it can).
    type :: struct_t
        character(:), allocatable :: tag, tdname, fname, why
        type(str_t), allocatable :: comps(:)
    end type struct_t

    type(str_t), allocatable :: toks(:)
    integer :: ntok = 0
    type(typedef_t), allocatable :: typedefs(:)
    type(struct_t), allocatable :: structs(:)
    !> The output: the types and enumerations, the interfaces, the skipped.
    type(str_t), allocatable :: types_out(:), ifaces_out(:), skipped_out(:)
    !> The Fortran names of the procedures written (lower case), and the
    !> kind and type names one interface imports.
    type(str_t), allocatable :: proc_names(:), imports(:)
    !> The C names of the procedures written, in the order of proc_names.
    character(:), allocatable :: c_names(:)

contains

    !> Write the module of interfaces to the C file path, named mname (by
    !> default the file's name with "_c"), to out_path (standard output if
    !> empty), preprocessing it with C compiler cc.
    subroutine c_interfaces(path, mname, out_path, cc)
        character(*), intent(in) :: path, mname, out_path, cc
        character(:), allocatable :: text, modname, stem
        integer :: k, u, ios
        type(str_t), allocatable :: lines(:)
        call preprocess(path, cc, text)
        call tokenize(text)
        allocate (typedefs(0), structs(0), types_out(0), ifaces_out(0), skipped_out(0), proc_names(0))
        allocate (character(63) :: c_names(0))
        call read_items()
        if (size(ifaces_out) == 0 .and. size(skipped_out) == 0 .and. size(types_out) == 0) &
            write (error_unit, '(a)') 'sfort: no C functions, structures or enumerations found in '//path
        if (len(mname) > 0) then
            modname = mname
        else
            stem = path(max(index(path, '/', back=.true.), index(path, '\', back=.true.)) + 1:)
            k = index(stem, '.', back=.true.)
            if (k > 1) stem = stem(1:k - 1)
            modname = fortran_name(stem)//'_c'
        end if
        allocate (lines(0))
        call push(lines, '! Interfaces to the C functions of '//base_name(path)//', written by sfort --c-interfaces.')
        call push(lines, '! C does not say whether a pointer argument is an array or one value the')
        call push(lines, '! function sets: the lines marked "check" say what to check.')
        call push(lines, 'module '//modname)
        call push(lines, '    use, intrinsic :: iso_c_binding')
        call push(lines, '    implicit none')
        do k = 1, size(types_out)
            call push(lines, types_out(k)%s)
        end do
        if (size(ifaces_out) > 0) then
            call push(lines, '')
            call push(lines, '    interface')
            do k = 1, size(ifaces_out)
                call push(lines, ifaces_out(k)%s)
            end do
            call push(lines, '    end interface')
        end if
        if (size(skipped_out) > 0) then
            call push(lines, '')
            call push(lines, '    ! Left out:')
            do k = 1, size(skipped_out)
                call push(lines, '    ! '//skipped_out(k)%s)
            end do
        end if
        call push(lines, 'end module '//modname)
        if (len(out_path) > 0) then
            open (newunit=u, file=out_path, status='replace', action='write', iostat=ios)
            if (ios /= 0) then
                write (error_unit, '(a)') 'sfort: cannot write "'//out_path//'"'
                call quit(EXIT_SOURCE_ERROR)
            end if
        else
            u = output_unit
        end if
        do k = 1, size(lines)
            write (u, '(a)') lines(k)%s
        end do
        if (len(out_path) > 0) close (u)
    end subroutine c_interfaces

    subroutine push(list, s)
        type(str_t), allocatable, intent(inout) :: list(:)
        character(*), intent(in) :: s
        list = [list, str_t(s)]
    end subroutine push

    function base_name(path) result(s)
        character(*), intent(in) :: path
        character(:), allocatable :: s
        s = path(max(index(path, '/', back=.true.), index(path, '\', back=.true.)) + 1:)
    end function base_name

    ! ------------------------------------------------------------ reading

    !> The text of file path itself, preprocessed by cc (gcc -E), without
    !> what its #include files give: the lines after a line marker that
    !> names the file.
    subroutine preprocess(path, cc, text)
        character(*), intent(in) :: path, cc
        character(:), allocatable, intent(out) :: text
        character(:), allocatable :: dir, out, log, cmd, line, mainf, cur
        integer :: es, cs, u, ios, q1, q2
        logical :: exists
        inquire (file=path, exist=exists)
        if (.not. exists) then
            write (error_unit, '(a)') 'sfort: cannot open "'//path//'"'
            call quit(EXIT_SOURCE_ERROR)
        end if
        dir = cache_dir()
        call make_dir(dir)
        out = dir//sep()//'cinterfaces_'//process_tag()//'.i'
        log = dir//sep()//'cinterfaces_'//process_tag()//'.log'
        cmd = cc//' -E "'//path//'" -o "'//out//'" > "'//log//'" 2>&1'
        if (windows()) cmd = '"'//cmd//'"'
        call execute_command_line(cmd, exitstat=es, cmdstat=cs)
        if (cs /= 0 .or. es /= 0) then
            write (error_unit, '(a)') 'sfort: '//cc//' could not preprocess '//path//'; its messages follow'
            call show_file(log)
            call quit(EXIT_SOURCE_ERROR)
        end if
        open (newunit=u, file=out, status='old', action='read', iostat=ios)
        if (ios /= 0) then
            write (error_unit, '(a)') 'sfort: cannot read the preprocessed '//path
            call quit(EXIT_SOURCE_ERROR)
        end if
        text = ''
        mainf = ''
        cur = ''
        do
            call read_line(u, line, ios)
            if (ios /= 0) exit
            if (len(line) > 0) then
                if (line(1:1) == '#') then
                    ! (# n "file" flags: the first names the file itself.)
                    q1 = index(line, '"')
                    q2 = index(line, '"', back=.true.)
                    if (q1 > 0 .and. q2 > q1) then
                        cur = line(q1 + 1:q2 - 1)
                        if (len(mainf) == 0) mainf = cur
                    end if
                    cycle
                end if
            end if
            if (cur == mainf) text = text//line//char(10)
        end do
        close (u, status='delete')
        open (newunit=u, file=log, status='old', iostat=ios)
        if (ios == 0) close (u, status='delete')
    end subroutine preprocess

    subroutine read_line(u, line, ios)
        integer, intent(in) :: u
        character(:), allocatable, intent(out) :: line
        integer, intent(out) :: ios
        character(512) :: buf
        integer :: n
        line = ''
        do
            read (u, '(a)', advance='no', iostat=ios, size=n) buf
            line = line//buf(1:n)
            if (ios /= 0) exit
        end do
        if (is_iostat_eor(ios)) ios = 0
        if (len(line) > 0) then
            if (line(len(line):) == char(13)) line = line(1:len(line) - 1)
        end if
    end subroutine read_line

    !> The tokens of text: names, numbers, string and character constants,
    !> "...", and single characters.
    subroutine tokenize(text)
        character(*), intent(in) :: text
        integer :: i, j, n
        character :: c, q
        allocate (toks(64))
        ntok = 0
        n = len(text)
        i = 1
        do while (i <= n)
            c = text(i:i)
            if (c == ' ' .or. c == char(9) .or. c == char(10) .or. c == char(13) .or. c == char(12)) then
                i = i + 1
                cycle
            end if
            j = i
            if (is_alpha(c) .or. c == '_') then
                do while (j < n)
                    if (.not. (is_alnum(text(j + 1:j + 1)) .or. text(j + 1:j + 1) == '_')) exit
                    j = j + 1
                end do
            else if (is_digit(c) .or. (c == '.' .and. i < n .and. is_digit(text(min(i + 1, n):min(i + 1, n))))) then
                do while (j < n)
                    if (.not. (is_alnum(text(j + 1:j + 1)) .or. text(j + 1:j + 1) == '.' .or. text(j + 1:j + 1) == '_')) exit
                    j = j + 1
                end do
            else if (c == '"' .or. c == "'") then
                q = c
                j = i + 1
                do while (j <= n)
                    if (text(j:j) == '\') then
                        j = j + 2
                        cycle
                    end if
                    if (text(j:j) == q) exit
                    j = j + 1
                end do
                j = min(j, n)
            else if (c == '.' .and. i + 2 <= n) then
                if (text(i:i + 2) == '...') j = i + 2
            end if
            call add_tok(text(i:j))
            i = j + 1
        end do
    end subroutine tokenize

    subroutine add_tok(s)
        character(*), intent(in) :: s
        type(str_t), allocatable :: tmp(:)
        if (ntok == size(toks)) then
            allocate (tmp(2*size(toks)))
            tmp(1:ntok) = toks(1:ntok)
            call move_alloc(tmp, toks)
        end if
        ntok = ntok + 1
        toks(ntok)%s = s
    end subroutine add_tok

    logical function is_alpha(c)
        character, intent(in) :: c
        is_alpha = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
    end function is_alpha

    logical function is_digit(c)
        character, intent(in) :: c
        is_digit = c >= '0' .and. c <= '9'
    end function is_digit

    logical function is_alnum(c)
        character, intent(in) :: c
        is_alnum = is_alpha(c) .or. is_digit(c)
    end function is_alnum

    !> The top-level items of the file, each a declaration ended by ";" or
    !> a function definition (its body skipped), in order.
    subroutine read_items()
        integer :: i, first, depth
        first = 1
        i = 1
        depth = 0
        do while (i <= ntok)
            select case (toks(i)%s)
            case ('(', '[')
                depth = depth + 1
            case (')', ']')
                depth = depth - 1
            case ('{')
                if (depth == 0 .and. i > first) then
                    if (toks(i - 1)%s == ')') then
                        ! A function definition: its header, then past its body.
                        call item(first, i - 1)
                        i = matching(i) + 1
                        first = i
                        cycle
                    end if
                end if
                ! (The body of a structure or enumeration: part of the item.)
                i = matching(i)
            case (';')
                if (depth == 0) then
                    if (i > first) call item(first, i - 1)
                    first = i + 1
                end if
            end select
            i = i + 1
        end do
    end subroutine read_items

    !> The index of the "}" that closes the "{" at token i.
    integer function matching(i) result(j)
        integer, intent(in) :: i
        integer :: depth
        depth = 0
        do j = i, ntok
            if (toks(j)%s == '{') depth = depth + 1
            if (toks(j)%s == '}') then
                depth = depth - 1
                if (depth == 0) return
            end if
        end do
        j = ntok
    end function matching

    logical function any_word(a, b, words) result(yes)
        integer, intent(in) :: a, b
        character(*), intent(in) :: words(:)
        integer :: k, w
        yes = .false.
        do k = a, b
            do w = 1, size(words)
                if (toks(k)%s == trim(words(w))) then
                    yes = .true.
                    return
                end if
            end do
        end do
    end function any_word

    !> One top-level item, tokens a..b: a typedef, a structure or enumeration
    !> definition, or a function declaration; anything else (variables) is
    !> passed over.
    subroutine item(a0, b)
        integer, intent(in) :: a0, b
        integer :: a, k
        a = a0
        ! (Attributes and storage classes that do not matter here.)
        do while (a <= b)
            if (.not. ignorable(toks(a)%s)) exit
            if (toks(a)%s == '__attribute__' .or. toks(a)%s == '__declspec') then
                a = skip_parens(a + 1)
                cycle
            end if
            a = a + 1
        end do
        if (a > b) return
        if (toks(a)%s == 'typedef') then
            call typedef_item(a + 1, b)
            return
        end if
        if (toks(a)%s == 'static') return
        do k = a, b
            if (toks(k)%s == 'static') return
        end do
        if ((toks(a)%s == 'struct' .or. toks(a)%s == 'union' .or. toks(a)%s == 'enum') .and. any_tok(a, b, '{')) then
            ! A definition, with or without variables after it.
            call aggregate(a, b, '')
            return
        end if
        if (any_tok(a, b, '(')) call function_item(a, b)
    end subroutine item

    logical function ignorable(s)
        character(*), intent(in) :: s
        select case (s)
        case ('extern', 'inline', '__inline', '__inline__', '__extension__', '__attribute__', '__declspec', &
              '__cdecl', '__stdcall', 'volatile', 'restrict', '__restrict', '__restrict__', '_Noreturn', &
              'register', 'auto', '__asm__', '__asm')
            ignorable = .true.
        case default
            ignorable = .false.
        end select
    end function ignorable

    !> The token after the parenthesized group starting at token i (if any).
    integer function skip_parens(i) result(j)
        integer, intent(in) :: i
        integer :: depth
        j = i
        if (j > ntok) return
        if (toks(j)%s /= '(') return
        depth = 0
        do while (j <= ntok)
            if (toks(j)%s == '(') depth = depth + 1
            if (toks(j)%s == ')') then
                depth = depth - 1
                if (depth == 0) exit
            end if
            j = j + 1
        end do
        j = j + 1
    end function skip_parens

    logical function any_tok(a, b, s) result(yes)
        integer, intent(in) :: a, b
        character(*), intent(in) :: s
        integer :: k
        yes = .false.
        do k = a, b
            if (toks(k)%s == s) then
                yes = .true.
                return
            end if
        end do
    end function any_tok

    ! ------------------------------------------------------- declarations

    !> typedef T name; typedef struct [tag] {...} name; typedef enum ... name.
    subroutine typedef_item(a, b)
        integer, intent(in) :: a, b
        type(ctype_t) :: t
        character(:), allocatable :: nm, why
        integer :: k
        if ((toks(a)%s == 'struct' .or. toks(a)%s == 'union' .or. toks(a)%s == 'enum') .and. any_tok(a, b, '{')) then
            ! (The name after the closing brace.)
            k = b
            nm = ''
            if (is_name(toks(b)%s)) nm = toks(b)%s
            call aggregate(a, b, nm)
            return
        end if
        call parse_decl(a, b, t, nm, why)
        if (len(why) > 0 .or. len(nm) == 0) return
        typedefs = [typedefs, typedef_t(nm, t)]
        ! (typedef struct tag name: the structure's Fortran name.)
        if (index(t%base, 'struct ') == 1 .and. t%nptr == 0) then
            do k = 1, size(structs)
                if (structs(k)%tag == t%base(8:) .and. len(structs(k)%tdname) == 0) structs(k)%tdname = nm
            end do
        end if
    end subroutine typedef_item

    !> struct/union/enum [tag] { ... } [name], tokens a..b; tdname: the
    !> typedef name, if it is a typedef.
    subroutine aggregate(a, b, tdname)
        integer, intent(in) :: a, b
        character(*), intent(in) :: tdname
        character(:), allocatable :: tag, nm
        integer :: lb, rb
        lb = a
        do while (toks(lb)%s /= '{')
            lb = lb + 1
        end do
        rb = matching(lb)
        tag = ''
        if (lb > a + 1) then
            if (is_name(toks(a + 1)%s)) tag = toks(a + 1)%s
        end if
        nm = tag
        if (len(tdname) > 0) nm = tdname
        select case (toks(a)%s)
        case ('enum')
            call enum_item(lb + 1, rb - 1, nm)
        case ('union')
            call skip_note('union '//nm//': Fortran has no interoperable unions')
        case default
            call struct_item(lb + 1, rb - 1, tag, tdname)
        end select
    end subroutine aggregate

    !> The components of a structure, tokens a..b, as a BIND(C) type.
    subroutine struct_item(a, b, tag, tdname)
        integer, intent(in) :: a, b
        character(*), intent(in) :: tag, tdname
        type(struct_t) :: st
        integer :: first, k, depth
        st%tag = tag
        st%tdname = tdname
        st%why = ''
        allocate (st%comps(0))
        if (len(tdname) > 0) then
            st%fname = fortran_name(tdname)
        else if (len(tag) > 0) then
            st%fname = fortran_name(tag)
        else
            return
        end if
        first = a
        depth = 0
        do k = a, b
            if (toks(k)%s == '{' .or. toks(k)%s == '(') depth = depth + 1
            if (toks(k)%s == '}' .or. toks(k)%s == ')') depth = depth - 1
            if (toks(k)%s == ';' .and. depth == 0) then
                if (k > first) call member(first, k - 1, st)
                first = k + 1
            end if
        end do
        structs = [structs, st]
        if (len(st%why) > 0) then
            call skip_note('struct '//st%fname//': '//st%why)
            return
        end if
        call push(types_out, '')
        call push(types_out, '    type, bind(c) :: '//st%fname)
        do k = 1, size(st%comps)
            call push(types_out, '        '//st%comps(k)%s)
        end do
        call push(types_out, '    end type '//st%fname)
    end subroutine struct_item

    !> One member declaration of a structure (T a, *b, c[4]), tokens a..b.
    subroutine member(a, b, st)
        integer, intent(in) :: a, b
        type(struct_t), intent(inout) :: st
        integer :: k, first, bstart
        type(ctype_t) :: t
        character(:), allocatable :: nm, why, decl, note
        if (any_tok(a, b, ':')) then
            st%why = 'a bit-field, which Fortran cannot declare'
            return
        end if
        if (any_tok(a, b, '{')) then
            st%why = 'a nested structure or union'
            return
        end if
        ! (The base type: the tokens before the first declarator.)
        bstart = a
        first = a
        do k = a, b + 1
            if (k <= b) then
                if (toks(k)%s /= ',') cycle
            end if
            if (first == a) then
                call parse_decl(a, k - 1, t, nm, why)
                bstart = base_end(a, k - 1)
            else
                call parse_decl_with_base(a, bstart, first, k - 1, t, nm, why)
            end if
            if (len(why) > 0) then
                st%why = why
                return
            end if
            call fortran_decl(t, .true., decl, note, why)
            if (len(why) > 0) then
                st%why = 'member '//nm//': '//why
                return
            end if
            decl = decl//' :: '//fortran_name(nm)
            if (len(t%dims) > 0 .and. t%nptr == 0) decl = decl//'('//t%dims//')'
            if (len(note) > 0) decl = decl//' ! '//note
            st%comps = [st%comps, str_t(decl)]
            first = k + 1
        end do
    end subroutine member

    !> enum { A, B = 3, ... }, tokens a..b, as Fortran enumerators.
    subroutine enum_item(a, b, nm)
        integer, intent(in) :: a, b
        character(*), intent(in) :: nm
        integer :: k, first
        type(str_t), allocatable :: lines(:)
        character(:), allocatable :: line, val
        allocate (lines(0))
        first = a
        do k = a, b + 1
            if (k <= b) then
                if (toks(k)%s /= ',') cycle
            end if
            if (k > first) then
                line = '        enumerator :: '//fortran_name(toks(first)%s)
                if (k - 1 >= first + 2) then
                    if (toks(first + 1)%s == '=') then
                        val = c_int_expr(first + 2, k - 1)
                        if (len(val) == 0) then
                            call skip_note('enum '//nm//': the value of '//toks(first)%s//' is not a plain integer')
                            return
                        end if
                        line = line//' = '//val
                    end if
                end if
                lines = [lines, str_t(line)]
            end if
            first = k + 1
        end do
        call push(types_out, '')
        if (len(nm) > 0) call push(types_out, '    ! enum '//nm)
        call push(types_out, '    enum, bind(c)')
        do k = 1, size(lines)
            call push(types_out, lines(k)%s)
        end do
        call push(types_out, '    end enum')
    end subroutine enum_item

    !> An integer constant expression of C, tokens a..b, as Fortran ("" if
    !> it is not made of integers, names and + - * / ( )).
    function c_int_expr(a, b) result(s)
        integer, intent(in) :: a, b
        character(:), allocatable :: s, t
        integer :: k, v, ios
        integer(i8) :: big
        s = ''
        do k = a, b
            t = toks(k)%s
            if (is_digit(t(1:1))) then
                ! (Suffixes u, l; hexadecimal and octal constants.)
                do while (len(t) > 1 .and. scan(t(len(t):), 'uUlL') > 0)
                    t = t(1:len(t) - 1)
                end do
                if (len(t) > 2 .and. (t(1:2) == '0x' .or. t(1:2) == '0X')) then
                    read (t(3:), '(z20)', iostat=ios) big
                    if (ios /= 0) then
                        s = ''
                        return
                    end if
                    t = int_str(big)
                else if (len(t) > 1 .and. t(1:1) == '0') then
                    read (t(2:), '(o20)', iostat=ios) big
                    if (ios /= 0) then
                        s = ''
                        return
                    end if
                    t = int_str(big)
                else
                    read (t, *, iostat=ios) v
                    if (ios /= 0) then
                        s = ''
                        return
                    end if
                end if
                s = s//t
            else if (is_name(t)) then
                s = s//fortran_name(t)
            else if (len(t) == 1 .and. index('+-*/()', t) > 0) then
                s = s//t
            else
                s = ''
                return
            end if
        end do
    end function c_int_expr

    !> A function declaration or definition header, tokens a..b.
    subroutine function_item(a, b)
        integer, intent(in) :: a, b
        integer :: lp, rp, k, first, depth, np
        type(ctype_t) :: rt
        type(ctype_t), allocatable :: pt(:)
        type(str_t), allocatable :: pn(:)
        character(:), allocatable :: nm, why, pname, sig
        logical :: variadic
        ! (The name: the token before the first "(" at depth 0; a pointer to
        ! a function, "int (*f)(int)", is a variable.)
        lp = 0
        do k = a, b
            if (toks(k)%s == '(') then
                lp = k
                exit
            end if
        end do
        if (lp <= a) return
        if (.not. is_name(toks(lp - 1)%s)) return
        nm = toks(lp - 1)%s
        if (nm == 'main') return
        rp = skip_parens(lp) - 1
        if (rp /= b) then
            ! (Something after the parameter list, as __attribute__: ignored;
            ! a second list would be a function returning a function pointer.)
            if (rp + 1 <= b) then
                if (toks(rp + 1)%s == '(') then
                    call skip_note(nm//': returns a pointer to a function, which is not written')
                    return
                end if
            end if
        end if
        sig = joined(a, rp)
        call parse_decl(a, lp - 1, rt, pname, why)
        if (len(why) > 0) then
            call skip_note(sig//': '//why)
            return
        end if
        ! The parameters.
        allocate (pt(0), pn(0))
        variadic = .false.
        np = 0
        first = lp + 1
        depth = 0
        do k = lp + 1, rp
            if (k < rp) then
                if (toks(k)%s == '(' .or. toks(k)%s == '[') depth = depth + 1
                if (toks(k)%s == ')' .or. toks(k)%s == ']') depth = depth - 1
                if (.not. (toks(k)%s == ',' .and. depth == 0)) cycle
            end if
            if (k > first) then
                if (toks(first)%s == '...') then
                    variadic = .true.
                else if (.not. (k - 1 == first .and. toks(first)%s == 'void')) then
                    np = np + 1
                    block
                        type(ctype_t) :: t
                        call parse_decl(first, k - 1, t, pname, why)
                        if (len(why) > 0) then
                            call skip_note(sig//': parameter '//int_str(int(np, kind=i8))//': '//why)
                            return
                        end if
                        if (len(pname) == 0) pname = 'arg'//int_str(int(np, kind=i8))
                        pt = [pt, t]
                        pn = [pn, str_t(pname)]
                    end block
                end if
            end if
            first = k + 1
        end do
        if (variadic) then
            call skip_note(sig//': variadic (...), which BIND(C) interfaces cannot declare')
            return
        end if
        call write_interface(nm, rt, pt, pn, sig)
    end subroutine function_item

    !> Tokens a..b as C text, for messages.
    function joined(a, b) result(s)
        integer, intent(in) :: a, b
        character(:), allocatable :: s
        integer :: k
        s = ''
        do k = a, b
            if (len(s) > 0) then
                if (.not. (toks(k)%s == ',' .or. toks(k)%s == ')' .or. s(len(s):) == '(' .or. &
                           toks(k)%s == '(' .or. s(len(s):) == '*')) s = s//' '
            end if
            s = s//toks(k)%s
        end do
    end function joined

    !> The end of the base type (its specifiers) of a declaration a..b:
    !> the last token before the first declarator.
    integer function base_end(a, b) result(e)
        integer, intent(in) :: a, b
        integer :: k
        logical :: have_type
        e = a - 1
        have_type = .false.
        k = a
        do while (k <= b)
            select case (toks(k)%s)
            case ('const', 'volatile', 'signed', 'unsigned', 'short', 'long', 'int', 'char', 'float', 'double', &
                  '_Bool', 'void', '_Complex', 'restrict', '__restrict', '__restrict__')
                if (toks(k)%s /= 'const' .and. toks(k)%s /= 'volatile') have_type = .true.
                e = k
            case ('struct', 'union', 'enum')
                have_type = .true.
                e = min(k + 1, b)
                k = e
            case default
                if (is_name(toks(k)%s) .and. .not. have_type) then
                    ! (A typedef name, as the type.)
                    have_type = .true.
                    e = k
                else
                    return
                end if
            end select
            k = k + 1
        end do
    end function base_end

    !> A declarator with the base type of tokens a..bend and its own tokens
    !> d1..d2 (as "*p" or "c[4]" after a comma).
    subroutine parse_decl_with_base(a, bend, d1, d2, t, nm, why)
        integer, intent(in) :: a, bend, d1, d2
        type(ctype_t), intent(out) :: t
        character(:), allocatable, intent(out) :: nm, why
        type(str_t), allocatable :: saved(:)
        integer :: k, n0
        ! (Built by copying the base's tokens before the declarator.)
        n0 = ntok
        saved = toks(1:ntok)
        do k = a, bend
            call add_tok(toks(k)%s)
        end do
        do k = d1, d2
            call add_tok(toks(k)%s)
        end do
        call parse_decl(n0 + 1, ntok, t, nm, why)
        ntok = n0
        toks(1:n0) = saved
    end subroutine parse_decl_with_base

    !> One declaration, tokens a..b (a parameter, a member, a function's
    !> return type and name, a typedef): its type and name ("" if none);
    !> why it cannot be written ("" if it can).
    subroutine parse_decl(a, b, t, nm, why)
        integer, intent(in) :: a, b
        type(ctype_t), intent(out) :: t
        character(:), allocatable, intent(out) :: nm, why
        integer :: k, nlong, j
        logical :: uns, sgn, shrt, chr, int_, flt, dbl, bool, vd, cplx, const_base, const_ptr
        character(:), allocatable :: tdn, sname
        nm = ''
        why = ''
        t%base = ''
        t%dims = ''
        nlong = 0
        uns = .false.
        sgn = .false.
        shrt = .false.
        chr = .false.
        int_ = .false.
        flt = .false.
        dbl = .false.
        bool = .false.
        vd = .false.
        cplx = .false.
        const_base = .false.
        const_ptr = .false.
        tdn = ''
        sname = ''
        k = a
        do while (k <= b)
            select case (toks(k)%s)
            case ('const')
                if (t%nptr == 0) then
                    const_base = .true.
                else
                    const_ptr = .true.
                end if
            case ('volatile', 'restrict', '__restrict', '__restrict__', 'extern', 'inline', '__inline', '__inline__', &
                  'register', '__extension__', '__cdecl', '__stdcall', '_Noreturn')
                continue
            case ('__attribute__', '__declspec')
                k = skip_parens(k + 1)
                cycle
            case ('unsigned'); uns = .true.
            case ('signed'); sgn = .true.
            case ('short'); shrt = .true.
            case ('long'); nlong = nlong + 1
            case ('int'); int_ = .true.
            case ('char'); chr = .true.
            case ('float'); flt = .true.
            case ('double'); dbl = .true.
            case ('_Bool', 'bool'); bool = .true.
            case ('void'); vd = .true.
            case ('_Complex', '__complex__'); cplx = .true.
            case ('struct', 'enum')
                if (k == b) then
                    why = 'a structure without a name'
                    return
                end if
                if (toks(k)%s == 'enum') then
                    int_ = .true.
                else
                    sname = 'struct '//toks(k + 1)%s
                end if
                k = k + 1
            case ('union')
                why = 'a union, which Fortran cannot declare'
                return
            case ('*')
                t%nptr = t%nptr + 1
                const_ptr = .false.
            case ('(')
                ! A pointer to a function: (*name)(parameters).
                if (k + 1 <= b) then
                    if (toks(k + 1)%s == '*') then
                        t%funptr = .true.
                        do j = k + 2, b
                            if (is_name(toks(j)%s)) then
                                nm = toks(j)%s
                                exit
                            end if
                            if (toks(j)%s == ')') exit
                        end do
                        t%base = 'void'
                        return
                    end if
                end if
                why = 'a declarator sfort does not read'
                return
            case ('[')
                ! An array: as a pointer for a parameter, its size kept.
                j = k + 1
                t%dims = ''
                do while (j <= b)
                    if (toks(j)%s == ']') exit
                    t%dims = t%dims//toks(j)%s
                    j = j + 1
                end do
                if (len(t%dims) == 0) t%dims = '*'
                k = j
            case default
                if (is_name(toks(k)%s)) then
                    if (len(tdn) == 0 .and. len(sname) == 0 .and. .not. any_base()) then
                        tdn = toks(k)%s
                    else
                        nm = toks(k)%s
                    end if
                else
                    why = 'unexpected "'//toks(k)%s//'"'
                    return
                end if
            end select
            k = k + 1
        end do
        t%is_const = const_base
        if (len(sname) > 0) then
            t%base = sname
        else if (len(tdn) > 0) then
            call resolve_typedef(tdn, t, why)
            return
        else if (vd) then
            t%base = 'void'
        else if (bool) then
            t%base = '_Bool'
        else if (cplx) then
            if (flt) then
                t%base = 'float _Complex'
            else if (nlong > 0) then
                t%base = 'long double _Complex'
            else
                t%base = 'double _Complex'
            end if
        else if (flt) then
            t%base = 'float'
        else if (dbl) then
            t%base = 'double'
            if (nlong > 0) t%base = 'long double'
        else if (chr) then
            t%base = 'char'
            if (uns) t%base = 'unsigned char'
            if (sgn) t%base = 'signed char'
        else if (shrt) then
            t%base = 'short'
        else if (nlong >= 2) then
            t%base = 'long long'
        else if (nlong == 1) then
            t%base = 'long'
        else if (int_ .or. uns .or. sgn) then
            t%base = 'int'
        else
            why = 'no type'
            return
        end if
        if (uns .and. .not. chr) t%base = 'unsigned '//t%base
        if (len(t%dims) > 0) then
            ! (An array parameter, T x[n]: a pointer.)
            continue
        end if
    contains
        logical function any_base()
            any_base = uns .or. sgn .or. shrt .or. nlong > 0 .or. int_ .or. chr .or. flt .or. dbl .or. bool .or. vd .or. cplx
        end function any_base

        !> The typedef name tdn as a type: one of the file, or of the C
        !> library (size_t, int32_t, ...), with t's own pointers.
        subroutine resolve_typedef(tdn, t, why)
            character(*), intent(in) :: tdn
            type(ctype_t), intent(inout) :: t
            character(:), allocatable, intent(inout) :: why
            integer :: q
            do q = size(typedefs), 1, -1
                if (typedefs(q)%name == tdn) then
                    t%nptr = t%nptr + typedefs(q)%t%nptr
                    t%funptr = typedefs(q)%t%funptr
                    if (typedefs(q)%t%nptr == 0) t%is_const = t%is_const .or. typedefs(q)%t%is_const
                    t%base = typedefs(q)%t%base
                    if (len(t%dims) == 0) t%dims = typedefs(q)%t%dims
                    return
                end if
            end do
            do q = 1, size(structs)
                if (structs(q)%tdname == tdn) then
                    t%base = 'struct '//structs(q)%tag
                    if (len(structs(q)%tag) == 0) t%base = 'typedef '//tdn
                    return
                end if
            end do
            if (len(scalar_kind(tdn)) > 0) then
                t%base = tdn
                return
            end if
            why = 'type "'//tdn//'" is not known (not defined in the file, nor a type of the C library)'
        end subroutine resolve_typedef
    end subroutine parse_decl

    logical function is_name(s)
        character(*), intent(in) :: s
        integer :: k
        is_name = .false.
        if (len(s) == 0) return
        if (.not. (is_alpha(s(1:1)) .or. s(1:1) == '_')) return
        do k = 2, len(s)
            if (.not. (is_alnum(s(k:k)) .or. s(k:k) == '_')) return
        end do
        is_name = .true.
    end function is_name

    ! ------------------------------------------------------------ writing

    !> The ISO_C_BINDING kind of a C scalar type ("" if none).
    function scalar_kind(base) result(k)
        character(*), intent(in) :: base
        character(:), allocatable :: k
        character(:), allocatable :: b
        b = base
        if (index(b, 'unsigned ') == 1) b = b(10:)
        select case (b)
        case ('int'); k = 'c_int'
        case ('short'); k = 'c_short'
        case ('long'); k = 'c_long'
        case ('long long'); k = 'c_long_long'
        case ('char'); k = 'c_char'
        case ('signed char'); k = 'c_signed_char'
        case ('float'); k = 'c_float'
        case ('double'); k = 'c_double'
        case ('long double'); k = 'c_long_double'
        case ('_Bool'); k = 'c_bool'
        case ('float _Complex'); k = 'c_float_complex'
        case ('double _Complex'); k = 'c_double_complex'
        case ('long double _Complex'); k = 'c_long_double_complex'
        case ('size_t', 'ssize_t'); k = 'c_size_t'
        case ('int8_t', 'uint8_t'); k = 'c_int8_t'
        case ('int16_t', 'uint16_t'); k = 'c_int16_t'
        case ('int32_t', 'uint32_t'); k = 'c_int32_t'
        case ('int64_t', 'uint64_t'); k = 'c_int64_t'
        case ('intptr_t', 'uintptr_t'); k = 'c_intptr_t'
        case ('ptrdiff_t'); k = 'c_ptrdiff_t'
        case ('intmax_t', 'uintmax_t'); k = 'c_intmax_t'
        case default; k = ''
        end select
        if (base == 'unsigned char') k = 'c_signed_char'
    end function scalar_kind

    !> The Fortran type of the C scalar type of ISO_C_BINDING kind kind, as
    !> integer(c_int).
    function scalar_type(kind) result(s)
        character(*), intent(in) :: kind
        character(:), allocatable :: s
        select case (kind)
        case ('c_char'); s = 'character(kind=c_char)'
        case ('c_float', 'c_double', 'c_long_double'); s = 'real('//kind//')'
        case ('c_bool'); s = 'logical(c_bool)'
        case ('c_float_complex', 'c_double_complex', 'c_long_double_complex'); s = 'complex('//kind//')'
        case default; s = 'integer('//kind//')'
        end select
    end function scalar_type

    !> The Fortran declaration (without "::" and name) of C type t: as a
    !> component (member) or a dummy argument; a note for a comment, and why
    !> it cannot be written ("" if it can). Kind and type names it uses are
    !> added to imports.
    subroutine fortran_decl(t, member, decl, note, why)
        type(ctype_t), intent(in) :: t
        logical, intent(in) :: member
        character(:), allocatable, intent(out) :: decl, note, why
        character(:), allocatable :: kind, sname
        integer :: q
        decl = ''
        note = ''
        why = ''
        if (t%funptr) then
            decl = 'type(c_funptr)'
            call use_name('c_funptr')
            if (.not. member) decl = decl//', value'
            note = 'a C function pointer: c_funloc of a BIND(C) procedure'
            return
        end if
        ! (A structure of the file: its BIND(C) type, if it has one.)
        sname = ''
        if (index(t%base, 'struct ') == 1 .or. index(t%base, 'typedef ') == 1) then
            do q = 1, size(structs)
                if ((index(t%base, 'struct ') == 1 .and. structs(q)%tag == t%base(8:)) .or. &
                    (index(t%base, 'typedef ') == 1 .and. structs(q)%tdname == t%base(9:))) then
                    if (len(structs(q)%why) == 0) sname = structs(q)%fname
                end if
            end do
        end if
        if (t%nptr >= 2 .or. (t%nptr == 1 .and. len(t%dims) > 0)) then
            ! A pointer to a pointer: a C pointer passed by reference.
            decl = 'type(c_ptr)'
            call use_name('c_ptr')
            note = 'check: the address of a C pointer the function may set'
            return
        end if
        if (t%nptr == 1 .or. (len(t%dims) > 0 .and. .not. member)) then
            if (member) then
                decl = 'type(c_ptr)'
                call use_name('c_ptr')
                return
            end if
            if (t%base == 'void') then
                decl = 'type(c_ptr), value'
                call use_name('c_ptr')
                return
            end if
            if (index(t%base, 'struct ') == 1 .or. index(t%base, 'typedef ') == 1) then
                if (len(sname) == 0) then
                    ! (A structure the file does not define: opaque.)
                    decl = 'type(c_ptr), value'
                    call use_name('c_ptr')
                    note = 'a pointer to '//t%base//', which the file does not define'
                    return
                end if
                decl = 'type('//sname//')'
                call use_name(sname)
                if (t%is_const) then
                    decl = decl//', intent(in)'
                else
                    note = 'check: one '//sname//', or an array of them (then add (*))'
                end if
                return
            end if
            kind = scalar_kind(t%base)
            if (len(kind) == 0) then
                why = 'type "'//t%base//'" has no interoperable Fortran type'
                return
            end if
            call use_name(kind)
            decl = scalar_type(kind)
            if (t%is_const) then
                decl = decl//', intent(in)'
            else if (kind /= 'c_char') then
                note = 'check: an array, or one value it sets (then no (*), intent(out))'
            end if
            if (index(t%base, 'unsigned ') == 1 .or. t%base(1:1) == 'u') &
                note = trim_note(note, 'unsigned in C')
            ! (The dimension goes after the name: marked by a trailing "|".)
            if (len(t%dims) > 0 .and. t%dims /= '*') then
                decl = decl//'|('//t%dims//')'
            else
                decl = decl//'|(*)'
            end if
            return
        end if
        ! A scalar (or an array member).
        if (t%base == 'void') then
            why = 'void is not a type of a value'
            return
        end if
        if (index(t%base, 'struct ') == 1 .or. index(t%base, 'typedef ') == 1) then
            if (len(sname) == 0) then
                why = t%base//' is not defined in the file, or has no BIND(C) type'
                return
            end if
            decl = 'type('//sname//')'
            call use_name(sname)
            if (.not. member) decl = decl//', value'
            return
        end if
        kind = scalar_kind(t%base)
        if (len(kind) == 0) then
            why = 'type "'//t%base//'" has no interoperable Fortran type'
            return
        end if
        call use_name(kind)
        decl = scalar_type(kind)
        if (.not. member) decl = decl//', value'
        if (index(t%base, 'unsigned ') == 1 .or. (t%base(1:1) == 'u' .and. t%base /= 'unsigned char')) &
            note = 'unsigned in C'
    end subroutine fortran_decl

    function trim_note(a, b) result(s)
        character(*), intent(in) :: a, b
        character(:), allocatable :: s
        if (len(a) == 0) then
            s = b
        else
            s = b//'; '//a
        end if
    end function trim_note

    subroutine use_name(nm)
        character(*), intent(in) :: nm
        integer :: k
        if (.not. allocated(imports)) allocate (imports(0))
        do k = 1, size(imports)
            if (imports(k)%s == nm) return
        end do
        imports = [imports, str_t(nm)]
    end subroutine use_name

    !> The interface of C function nm (return type rt, parameters pt
    !> named pn); sig: its C declaration, for messages.
    subroutine write_interface(nm, rt, pt, pn, sig)
        character(*), intent(in) :: nm, sig
        type(ctype_t), intent(in) :: rt
        type(ctype_t), intent(in) :: pt(:)
        type(str_t), intent(in) :: pn(:)
        type(str_t), allocatable :: body(:), dnames(:)
        character(:), allocatable :: fname, decl, note, why, args, rname, rdecl, line, imp
        integer :: k, j, bar
        logical :: is_sub
        if (allocated(imports)) deallocate (imports)
        allocate (imports(0), body(0), dnames(0))
        fname = fortran_name(nm)
        do k = 1, size(proc_names)
            if (proc_names(k)%s /= lower(fname)) cycle
            ! (Declared twice, as a prototype and a definition: written once;
            ! two names Fortran does not tell apart: the second left out.)
            if (any(c_names == nm)) return
            call skip_note(sig//': its name is the same as another''s in Fortran, which ignores case')
            return
        end do
        ! The dummies' names: Fortran names, none the function's or another's.
        do k = 1, size(pt)
            line = fortran_name(pn(k)%s)
            do
                if (lower(line) /= lower(fname) .and. .not. taken(line)) exit
                line = line//'_'
            end do
            dnames = [dnames, str_t(line)]
        end do
        args = ''
        do k = 1, size(pt)
            if (k > 1) args = args//', '
            args = args//dnames(k)%s
            call fortran_decl(pt(k), .false., decl, note, why)
            if (len(why) > 0) then
                call skip_note(sig//': parameter '//pn(k)%s//': '//why)
                return
            end if
            bar = index(decl, '|')
            if (bar > 0) then
                line = '            '//decl(1:bar - 1)//' :: '//dnames(k)%s//decl(bar + 1:)
            else
                line = '            '//decl//' :: '//dnames(k)%s
            end if
            if (len(note) > 0) line = line//' ! '//note
            body = [body, str_t(line)]
        end do
        is_sub = rt%base == 'void' .and. rt%nptr == 0 .and. .not. rt%funptr
        if (.not. is_sub) then
            rname = 'res'
            do
                if (.not. taken(rname) .and. lower(rname) /= lower(fname)) exit
                rname = rname//'_'
            end do
            if (rt%nptr > 0) then
                rdecl = 'type(c_ptr)'
                call use_name('c_ptr')
                note = 'a C pointer'
                if (rt%base == 'char') note = 'a C string (c_f_pointer to characters)'
            else
                call fortran_decl(rt, .true., rdecl, note, why)
                if (len(why) > 0) then
                    call skip_note(sig//': the result: '//why)
                    return
                end if
            end if
            line = '            '//rdecl//' :: '//rname
            if (len(note) > 0) line = line//' ! '//note
            body = [body, str_t(line)]
        end if
        proc_names = [proc_names, str_t(lower(fname))]
        c_names = [character(63) :: c_names, nm]
        call push(ifaces_out, '')
        if (is_sub) then
            call push(ifaces_out, '        subroutine '//fname//'('//args//') bind(c, name='''//nm//''')')
        else
            call push(ifaces_out, '        function '//fname//'('//args//') result('//rname//') bind(c, name='''//nm//''')')
        end if
        if (size(imports) > 0) then
            imp = '            import :: '
            do j = 1, size(imports)
                if (j > 1) imp = imp//', '
                imp = imp//imports(j)%s
            end do
            call push(ifaces_out, imp)
        end if
        call push(ifaces_out, '            implicit none')
        do k = 1, size(body)
            call push(ifaces_out, body(k)%s)
        end do
        if (is_sub) then
            call push(ifaces_out, '        end subroutine '//fname)
        else
            call push(ifaces_out, '        end function '//fname)
        end if
    contains
        logical function taken(s)
            character(*), intent(in) :: s
            integer :: q
            taken = .false.
            do q = 1, size(dnames)
                if (lower(dnames(q)%s) == lower(s)) taken = .true.
            end do
        end function taken
    end subroutine write_interface

    !> A C name as a Fortran name: one beginning with "_" gets "c" before it.
    function fortran_name(nm) result(s)
        character(*), intent(in) :: nm
        character(:), allocatable :: s
        s = nm
        if (len(s) == 0) return
        if (s(1:1) == '_') s = 'c'//s
    end function fortran_name

    subroutine skip_note(s)
        character(*), intent(in) :: s
        call push(skipped_out, s)
    end subroutine skip_note

end module sf_cinterfaces
