! SPDX-License-Identifier: MIT
!> Recursive-descent parser producing the sf_ast tree.
!> Note: helpers that create nodes may reallocate the node array, so results are
!> always stored in a local before being written into another node.
module sf_parser
    use sf_base, only: die, EXIT_SOURCE_ERROR, i8, warning, warning_on, W_ATTRIBUTE_STATEMENT, local_line
    use sf_std, only: std_level, std_require, std_extension, std_deleted, std_obsolescent
    use sf_std, only: std_level, std_require, std_extension, std_deleted, std_obsolescent
    use sf_lexer
    use sf_ast
    implicit none
    private
    public :: parse_source

    type(token_list_t) :: tl
    integer :: p
    !> (-std: in the values of a DATA statement, where BOZ constants are F77.)
    logical :: in_data_values = .false.
    !> Depth of (/ ... /) constructors, where "/)" ends the constructor rather
    !> than continuing a division.
    integer :: slash_depth = 0

    !> Statement heads that end a block.
    integer, parameter :: S_NONE = 0, S_END_PROGRAM = 1, S_END_DO = 2, S_END_IF = 3, &
                          S_ELSE = 4, S_ELSE_IF = 5, S_END = 6, S_END_FUNCTION = 7, &
                          S_END_MODULE = 8, S_CONTAINS = 9, S_END_SUBROUTINE = 10, S_CASE = 11, &
                          S_END_SELECT = 12, S_END_TYPE = 13, S_ELSEWHERE = 14, S_END_WHERE = 15, &
                          S_END_INTERFACE = 16, S_END_BLOCK = 17, S_END_ASSOCIATE = 18, S_GUARD = 19, &
                          S_END_FORALL = 20, S_END_PROCEDURE = 21, S_END_SUBMODULE = 22, S_RANK = 23, &
                          S_END_CRITICAL = 24

    !> Inside the CONTAINS part of a program or procedure.
    integer :: internal_depth = 0
    !> (The BLOCK DATA units seen, for the names of their subroutines.)
    integer :: nblock_data = 0
    !> The NAME= expression of the last BIND(C, NAME=...) parsed, or 0.
    integer :: bind_name_expr = 0
    !> Inside SELECT RANK, where RANK (n) and RANK DEFAULT begin blocks.
    integer :: rank_depth = 0

    !> The label of an END IF or END SELECT just parsed, for a CONTINUE after
    !> the construct; the label that ended a labeled DO, for loops sharing it.
    integer :: block_end_label = 0, shared_end = 0

    !> FORMAT statements, and the I/O statements that refer to them by label,
    !> of the program units being parsed (a procedure's internal procedures
    !> are above it). When a unit ends, each reference becomes an N_STR node
    !> holding the format, so later stages see a format given as a string.
    type :: format_t
        integer :: label = 0, node = 0, line = 0, col = 0
        character(:), allocatable :: text
    end type format_t
    type(format_t), allocatable :: fmt_defs(:), fmt_refs(:)
    integer :: nfmt_defs = 0, nfmt_refs = 0

contains

    !> Parse the whole source text src: tokenize it, then the program units in
    !> turn (main program, modules, submodules, external procedures, BLOCK
    !> DATA) as kids of an N_FILE root.
    integer function parse_source(src, library) result(root)
        character(*), intent(in) :: src
        !> Whether a file without a main program is fine (sfix, which edits
        !> any source file).
        logical, intent(in), optional :: library
        integer :: u, lbl
        logical :: have_program
        call tokenize(src, tl)
        p = 1
        root = new_node(N_FILE, 1, 1)
        have_program = .false.
        do
            call skip_eos()
            if (tk(0) == T_EOF) exit
            ! (A label on a MODULE, SUBMODULE, BLOCK DATA, PROGRAM or
            ! procedure statement: no statement can branch to it.)
            if (tk(0) == T_INT .and. tk(1) == T_NAME) then
                if (is_word(1, 'module') .or. is_word(1, 'submodule') .or. is_word(1, 'program') .or. &
                    is_word(1, 'block') .or. is_word(1, 'blockdata')) then
                    lbl = read_label()
                else
                    p = p + 1
                    if (.not. starts_procedure()) then
                        p = p - 1
                    else
                        p = p - 1
                        lbl = read_label()
                    end if
                end if
            end if
            if (starts_procedure()) then
                ! An external procedure.
                u = parse_function()
                call add_kid(root, u)
                cycle
            end if
            if (is_word(0, 'submodule') .and. is_op(1, '(')) then
                ! (Anywhere: it is merged into its module once all is parsed.)
                u = parse_submodule()
                call add_kid(root, u)
                cycle
            end if
            if ((is_word(0, 'block') .and. is_word(1, 'data')) .or. is_word(0, 'blockdata')) then
                ! BLOCK DATA: initial values of COMMON blocks.
                u = parse_block_data()
                call add_kid(root, u)
                cycle
            end if
            if (is_word(0, 'module') .and. tk(1) == T_NAME .and. .not. is_word(1, 'procedure')) then
                ! (After the main program too: program units come in any
                ! order, though a module must come before the units that use
                ! it, as gfortran and ifx compile them in turn.)
                u = parse_module()
            else
                if (have_program) call error_here('only one main program is supported; text follows END PROGRAM')
                u = parse_program()
                have_program = .true.
            end if
            call add_kid(root, u)
        end do
        if (.not. have_program) then
            if (.not. present(library)) call error_here('the file has no main program')
            if (.not. library) call error_here('the file has no main program')
        end if
        call merge_submodules(root)
        call resolve_typeofs(root, [integer ::])
    end function parse_source

    !> TYPEOF(x) and CLASSOF(x) declarations (F2023) whose x is declared in
    !> the same unit or BLOCK, or a host (chain, innermost last): x's type
    !> spec, with its kind and length expressions, which name what is visible
    !> there too. Others are left for the compiler, which uses x's symbol.
    recursive subroutine resolve_typeofs(u, chain)
        integer, value :: u
        integer, intent(in) :: chain(:)
        integer :: j, k
        do j = 1, nkids(u)
            k = kid(u, j)
            select case (nodes(k)%kind)
            case (N_DECL)
                if (nodes(k)%op == BASE_TYPEOF) call resolve_typeof(k, [chain, u], 0)
                if (nodes(k)%b /= 0) then
                    if (nodes(nodes(k)%b)%ival == 2) then
                        call rank_shape(nodes(k)%b, [chain, u])
                        if (nodes(nodes(k)%b)%ival == 3) nodes(k)%b = 0
                    end if
                end if
            case (N_FUNCTION, N_MODULE, N_PROGRAM)
                if (nodes(u)%kind == N_FILE) then
                    call resolve_typeofs(k, [integer ::])
                else
                    call resolve_typeofs(k, [chain, u])
                end if
            case (N_CONTAINS)
                ! (Its procedures' host is u.)
                call resolve_typeofs(k, [chain, u])
            case default
                call find_blocks(k, [chain, u])
            end select
        end do
    contains
        recursive subroutine find_blocks(s, ch)
            integer, value :: s
            integer, intent(in) :: ch(:)
            integer :: q
            if (s <= 0) return
            if (nodes(s)%kind == N_BLOCK) then
                call resolve_typeofs(s, ch)
                return
            end if
            if (nodes(s)%kind < N_PROGRAM) return
            do q = 1, nkids(s)
                call find_blocks(kid(s, q), ch)
            end do
        end subroutine find_blocks
    end subroutine resolve_typeofs

    !> A RANK(n) clause's shape sh (N_SHAPE, ival = 2, a = n): with n an
    !> INTEGER literal, n dimensions ":" (ival 0, or ival 3 for RANK(0), a
    !> scalar); otherwise left for resolve_typeofs (chain: where to find n).
    subroutine rank_shape(sh, chain)
        integer, value :: sh
        integer, intent(in), optional :: chain(:)
        integer :: e, r, j, q, s, src, rng
        e = nodes(sh)%a
        r = -1
        if (nodes(e)%kind == N_INT) then
            r = int(lit_int(nodes(e)%name))
        else if (nodes(e)%kind == N_NAME .and. present(chain)) then
            ! A named constant of the unit or a host, with a literal value.
            search: do j = size(chain), 1, -1
                s = chain(j)
                do q = 1, nkids(s)
                    src = kid(s, q)
                    if (nodes(src)%kind /= N_DECL) cycle
                    if (iand(nodes(src)%ival, int(DECL_PARAMETER, kind=i8)) == 0) cycle
                    do rng = 1, nkids(src)
                        if (nodes(kid(src, rng))%name /= nodes(e)%name) cycle
                        if (nodes(kid(src, rng))%a == 0) cycle
                        if (nodes(nodes(kid(src, rng))%a)%kind /= N_INT) cycle
                        r = int(lit_int(nodes(nodes(kid(src, rng))%a)%name))
                        exit search
                    end do
                end do
            end do search
        else if (nodes(e)%kind /= N_NAME) then
            call error_at_node(e, 'RANK needs an INTEGER literal or a named constant')
        end if
        if (r < 0) then
            if (present(chain)) call error_at_node(e, 'RANK needs an INTEGER literal, or a named constant '// &
                                                   'with a literal value in this unit or a host')
            return
        end if
        if (r > 15) call error_at_node(e, 'the rank in RANK must be from 0 to 15')
        nodes(sh)%ival = 0
        nodes(sh)%nk = 0
        if (r == 0) nodes(sh)%ival = 3
        do j = 1, r
            rng = new_node(N_RANGE, nodes(sh)%line, nodes(sh)%col)
            call add_kid(sh, rng)
        end do
    end subroutine rank_shape

    !> The value of INTEGER literal text, such as 3 or 3_8.
    integer(i8) function lit_int(text) result(v)
        character(*), intent(in) :: text
        integer :: k, ios
        k = index(text, '_')
        if (k == 0) k = len(text) + 1
        read (text(1:k - 1), *, iostat=ios) v
        if (ios /= 0) v = -1
    end function lit_int

    ! ------------------------------------------------------------ coarrays
    !> [lo:hi, ..., lo:*] after a coarray's name: an N_SHAPE of N_RANGE (ival
    !> 1 on one ending in "*"; a deferred coshape [:] has empty ranges).
    integer function parse_coshape() result(sh)
        integer :: spec, lo, l, c
        sh = new_node(N_SHAPE, cur_line(), cur_col())
        call expect_op('[')
        do
            l = cur_line(); c = cur_col()
            spec = new_node(N_RANGE, l, c)
            if (is_op(0, '*')) then
                p = p + 1
                nodes(spec)%ival = 1
            else if (is_op(0, ':')) then
                p = p + 1
            else
                lo = parse_expr()
                if (is_op(0, ':')) then
                    p = p + 1
                    nodes(spec)%a = lo
                    if (is_op(0, '*')) then
                        p = p + 1
                        nodes(spec)%ival = 1
                    else
                        call set_b(spec, parse_expr())
                    end if
                else
                    nodes(spec)%b = lo
                end if
            end if
            call add_kid(sh, spec)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(']')
    end function parse_coshape

    !> An image selector after designator d: d[i, j, STAT=s].
    integer function parse_image_selector(d) result(e)
        integer, value :: d
        integer :: x, kw
        e = new_node(N_COINDEX, cur_line(), cur_col())
        nodes(e)%a = d
        call expect_op('[')
        do
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                kw = new_node(N_KWARG, cur_line(), cur_col())
                nodes(kw)%name = tx(0)
                p = p + 2
                call set_a(kw, parse_expr())
                call add_kid(e, kw)
            else if (is_op(0, '*')) then
                ! (In ALLOCATE: a(n)[*].)
                x = new_node(N_RANGE, cur_line(), cur_col())
                nodes(x)%ival = 1
                p = p + 1
                call add_kid(e, x)
            else
                x = parse_subscript()
                if (nodes(x)%kind == N_RANGE .and. is_op(0, '*')) then
                    p = p + 1
                    nodes(x)%ival = 1
                end if
                call add_kid(e, x)
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(']')
    end function parse_image_selector

    !> [name:] CRITICAL [(STAT=, ERRMSG=)] ... END CRITICAL [name]: an N_BLOCK
    !> with ival = 2.
    recursive integer function parse_critical(cname) result(s)
        character(*), intent(in) :: cname
        integer :: line, col, stop_at
        line = cur_line()
        col = cur_col()
        s = new_node(N_BLOCK, line, col)
        nodes(s)%name = cname
        nodes(s)%ival = 2
        p = p + 1
        if (is_op(0, '(')) then
            call set_a(s, new_node(N_ARGLIST, cur_line(), cur_col()))
            p = p + 1
            call parse_args(nodes(s)%a)
        end if
        call expect_eos()
        call parse_block(s, stop_at)
        if (stop_at /= S_END_CRITICAL) then
            if (stop_at == S_END_PROGRAM .or. stop_at == S_END) call stray_end(stop_at, 'CRITICAL', line, col)
            call stray_end(stop_at)
        end if
        call end_construct('CRITICAL', cname)
    end function parse_critical

    !> SYNC ALL [(...)], SYNC IMAGES (set [, ...]), SYNC MEMORY [(...)].
    integer function parse_sync() result(s)
        character(:), allocatable :: what
        integer :: k
        s = new_node(N_SYNC, cur_line(), cur_col())
        if (tx(0) == 'sync') then
            p = p + 1
            if (tk(0) /= T_NAME) call error_here('expected ALL, IMAGES or MEMORY after SYNC'//found())
            what = tx(0)
        else
            what = tx(0)
            what = what(5:)
        end if
        p = p + 1
        select case (what)
        case ('all'); nodes(s)%op = 1
        case ('images'); nodes(s)%op = 2
        case ('memory'); nodes(s)%op = 3
        case ('team'); call error_here('teams (SYNC TEAM) are not supported yet')
        case default; call error_here('expected ALL, IMAGES or MEMORY after SYNC')
        end select
        if (nodes(s)%op == 2 .and. .not. is_op(0, '(')) call error_here('SYNC IMAGES needs (image set)')
        if (is_op(0, '(')) then
            p = p + 1
            if (nodes(s)%op == 2) then
                if (is_op(0, '*')) then
                    nodes(s)%ival = 1
                    p = p + 1
                else
                    call set_a(s, parse_expr())
                end if
                if (is_op(0, ',')) then
                    p = p + 1
                else
                    call expect_op(')')
                    call expect_eos()
                    return
                end if
            end if
            if (is_op(0, ')')) then
                p = p + 1
            else
                call parse_args(s)
            end if
            do k = 1, nkids(s)
                if (nodes(kid(s, k))%kind /= N_KWARG) call error_at_node(kid(s, k), 'expected STAT= or ERRMSG=')
            end do
        end if
        call expect_eos()
    end function parse_sync

    !> LOCK (lock-variable [, ACQUIRED_LOCK=, STAT=, ERRMSG=]) and UNLOCK.
    integer function parse_lock() result(s)
        integer :: list
        s = new_node(N_LOCK, cur_line(), cur_col())
        nodes(s)%op = merge(1, 2, tx(0) == 'lock')
        p = p + 1
        call expect_op('(')
        list = new_node(N_ARGLIST, cur_line(), cur_col())
        call parse_args(list)
        if (nkids(list) == 0) call error_here('LOCK and UNLOCK need a lock variable')
        nodes(s)%a = kid(list, 1)
        nodes(s)%kids = nodes(list)%kids(2:nkids(list))
        nodes(s)%nk = nkids(list) - 1
        call expect_eos()
    end function parse_lock

    !> EVENT POST (event-variable [, STAT=, ERRMSG=]) and EVENT WAIT (...,
    !> UNTIL_COUNT=).
    integer function parse_event() result(s)
        integer :: list
        s = new_node(N_EVENT, cur_line(), cur_col())
        p = p + 1
        if (is_word(0, 'post')) then
            nodes(s)%op = 1
        else if (is_word(0, 'wait')) then
            nodes(s)%op = 2
        else
            call error_here('expected POST or WAIT after EVENT'//found())
        end if
        p = p + 1
        call expect_op('(')
        list = new_node(N_ARGLIST, cur_line(), cur_col())
        call parse_args(list)
        if (nkids(list) == 0) call error_here('EVENT POST and EVENT WAIT need an event variable')
        nodes(s)%a = kid(list, 1)
        nodes(s)%kids = nodes(list)%kids(2:nkids(list))
        nodes(s)%nk = nkids(list) - 1
        call expect_eos()
    end function parse_event

    !> NAMELIST /group/ a, b [[,] /group2/ c, ...]
    integer function parse_namelist() result(s)
        integer :: g, n
        s = new_node(N_NAMELIST, cur_line(), cur_col())
        p = p + 1
        do
            call expect_op('/')
            g = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(g)%name = expect_name('a namelist group name')
            call expect_op('/')
            call add_kid(s, g)
            do
                n = new_node(N_NAME, cur_line(), cur_col())
                nodes(n)%name = expect_name('a variable name')
                call add_kid(g, n)
                if (is_op(0, ',')) then
                    p = p + 1
                    if (is_op(0, '/')) exit
                else
                    exit
                end if
            end do
            if (.not. is_op(0, '/')) exit
        end do
        call expect_eos()
    end function parse_namelist

    !> A mode specifier (DECIMAL=, SIGN=, ...) of READ or WRITE s, at name =.
    subroutine add_mode(s)
        integer, value :: s
        integer :: kw, v
        if (nodes(s)%modes == 0) call set_modes(s, new_node(N_ARGLIST, cur_line(), cur_col()))
        kw = new_node(N_KWARG, cur_line(), cur_col())
        nodes(kw)%name = tx(0)
        p = p + 2
        v = parse_expr()
        nodes(kw)%a = v
        call add_kid(nodes(s)%modes, kw)
    end subroutine add_mode

    subroutine error_at_node(n, msg)
        integer, value :: n
        character(*), intent(in) :: msg
        call die(nodes(n)%line, nodes(n)%col, msg, EXIT_SOURCE_ERROR)
    end subroutine error_at_node

    !> TYPEOF(x) or CLASSOF(x) declaration d (F2023): given the type, kind and
    !> attributes of x's declaration, following chains of such declarations.
    recursive subroutine resolve_typeof(d, chain, depth)
        integer, value :: d, depth
        integer, intent(in) :: chain(:)
        integer :: i, j, q, s, src
        character(:), allocatable :: x
        logical :: classof
        x = nodes(d)%name
        classof = iand(nodes(d)%ival, int(DECL_CLASS, kind=i8)) /= 0
        if (depth > 20) return
        do i = size(chain), 1, -1
            s = chain(i)
            do j = 1, nkids(s)
                src = kid(s, j)
                if (nodes(src)%kind /= N_DECL) cycle
                do q = 1, nkids(src)
                    if (nodes(kid(src, q))%name /= x) cycle
                    if (src == d) then
                        call error_at_node(d, '"'//x//'" cannot be declared with TYPEOF or CLASSOF of itself')
                    end if
                    if (nodes(src)%op == BASE_TYPEOF) call resolve_typeof(src, chain(1:i), depth + 1)
                    if (nodes(src)%op == BASE_TYPEOF) return
                    if (nodes(src)%op == BASE_IMPLICIT) cycle
                    if (classof .and. nodes(src)%op /= BASE_DERIVED) &
                        call error_at_node(d, 'CLASSOF needs an object of derived type, and "'//x//'" is not')
                    if (.not. classof .and. nodes(src)%name == '*') &
                        call error_at_node(d, 'TYPEOF cannot name the unlimited polymorphic "'//x//'"')
                    nodes(d)%op = nodes(src)%op
                    nodes(d)%a = nodes(src)%a
                    nodes(d)%c = nodes(src)%c
                    nodes(d)%d = nodes(src)%d
                    nodes(d)%name = nodes(src)%name
                    nodes(d)%ival = ior(nodes(d)%ival, iand(nodes(src)%ival, int(DECL_LEN_STAR + DECL_LEN_COLON, kind=i8)))
                    return
                end do
            end do
        end do
    end subroutine resolve_typeof

    !> Whether the statement here starts a function or subroutine: prefixes
    !> (types, PURE, RECURSIVE, ...) then FUNCTION or SUBROUTINE and a name.
    logical function starts_procedure()
        integer :: j, depth
        starts_procedure = .false.
        if (tk(0) /= T_NAME) return
        select case (tx(0))
        case ('function', 'subroutine', 'pure', 'simple', 'elemental', 'impure', 'recursive', 'non_recursive', 'module', &
              'integer', &
              'real', 'logical', 'double', 'doubleprecision', 'complex', 'doublecomplex', 'character', 'type')
        case default
            return
        end select
        j = 0
        depth = 0
        do while (tk(j) /= T_EOS .and. tk(j) /= T_EOF)
            if (is_op(j, '(')) depth = depth + 1
            if (is_op(j, ')')) depth = depth - 1
            ! (A declaration; but not the = of a kind selector, integer(kind=8).)
            if (is_op(j, '::') .or. (is_op(j, '=') .and. depth == 0)) return
            if ((is_word(j, 'function') .or. is_word(j, 'subroutine')) .and. tk(j + 1) == T_NAME) then
                starts_procedure = .true.
                return
            end if
            j = j + 1
        end do
    end function starts_procedure

    !> MODULE name, specification statements, [CONTAINS functions], END MODULE.
    integer function parse_module() result(m)
        integer :: stop_at, f
        character(:), allocatable :: mname
        m = new_node(N_MODULE, cur_line(), cur_col())
        p = p + 1
        mname = expect_name('a module name')
        nodes(m)%name = mname
        call expect_eos()
        call parse_block(m, stop_at)
        call normalize_spec(m, 0)
        if (stop_at == S_CONTAINS) then
            p = p + 1
            call expect_eos()
            do
                call skip_eos()
                if (tk(0) == T_EOF) call error_here('unexpected end of file: missing END MODULE')
                ! (A label on a procedure or END statement: not a branch target.)
                if (tk(0) == T_INT) f = read_label()
                stop_at = block_end()
                if (stop_at == S_END_MODULE .or. stop_at == S_END) exit
                if (is_word(0, 'module') .and. is_word(1, 'procedure')) then
                    f = parse_separate_procedure()
                else
                    f = parse_function()
                end if
                call add_kid(m, f)
            end do
        else if (stop_at /= S_END_MODULE .and. stop_at /= S_END) then
            if (stop_at == S_END_PROGRAM) call error_here('expected END MODULE')
            call stray_end(stop_at)
        end if
        ! END MODULE [name], or END alone
        nodes(m)%end_line = cur_line()
        if (stop_at == S_END) then
            p = p + 1
            call expect_eos()
            return
        end if
        if (is_word(0, 'endmodule')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= mname) call error_here('END MODULE name "'//tx(0)//'" does not match "'//mname//'"')
            p = p + 1
        end if
        call expect_eos()
    end function parse_module

    !> SUBMODULE (ancestor[:parent]) name, specification statements,
    !> [CONTAINS procedures], END SUBMODULE: an N_MODULE with op = 1 (see
    !> sf_ast), merged into its module by merge_submodules.
    integer function parse_submodule() result(m)
        integer :: stop_at, f, a, b
        character(:), allocatable :: mname
        m = new_node(N_MODULE, cur_line(), cur_col())
        nodes(m)%op = 1
        p = p + 1
        call expect_op('(')
        a = new_node(N_NAME, cur_line(), cur_col())
        nodes(a)%name = expect_name('the name of the ancestor module')
        nodes(m)%a = a
        if (is_op(0, ':')) then
            p = p + 1
            b = new_node(N_NAME, cur_line(), cur_col())
            nodes(b)%name = expect_name('the name of the parent submodule')
            nodes(m)%b = b
        end if
        call expect_op(')')
        mname = expect_name('a submodule name')
        nodes(m)%name = mname
        call expect_eos()
        call parse_block(m, stop_at)
        call normalize_spec(m, 0)
        if (stop_at == S_CONTAINS) then
            p = p + 1
            call expect_eos()
            do
                call skip_eos()
                if (tk(0) == T_EOF) call error_here('unexpected end of file: missing END SUBMODULE')
                if (tk(0) == T_INT) f = read_label()
                stop_at = block_end()
                if (stop_at == S_END_SUBMODULE .or. stop_at == S_END) exit
                if (is_word(0, 'module') .and. is_word(1, 'procedure')) then
                    f = parse_separate_procedure()
                else
                    f = parse_function()
                end if
                call add_kid(m, f)
            end do
        else if (stop_at /= S_END_SUBMODULE .and. stop_at /= S_END) then
            if (stop_at == S_END_PROGRAM .or. stop_at == S_END_MODULE) call error_here('expected END SUBMODULE')
            call stray_end(stop_at)
        end if
        ! END SUBMODULE [name], or END alone
        nodes(m)%end_line = cur_line()
        if (stop_at == S_END) then
            p = p + 1
            call expect_eos()
            return
        end if
        if (is_word(0, 'endsubmodule')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= mname) call error_here('END SUBMODULE name "'//tx(0)//'" does not match "'//mname//'"')
            p = p + 1
        end if
        call expect_eos()
    end function parse_submodule

    !> MODULE PROCEDURE name, body, END [PROCEDURE [name]]: a separate module
    !> procedure whose interface (dummies, result, their declarations) is that
    !> of its interface body (FN_MODPROC; merge_submodules completes it).
    recursive integer function parse_separate_procedure() result(f)
        integer :: stop_at, args, d0, r0, line, col
        character(:), allocatable :: fname
        d0 = nfmt_defs
        r0 = nfmt_refs
        line = cur_line()
        col = cur_col()
        p = p + 2
        fname = expect_name('a procedure name')
        call expect_eos()
        f = new_node(N_FUNCTION, line, col)
        nodes(f)%name = fname
        nodes(f)%ival = FN_MODPROC
        args = new_node(N_ARGLIST, line, col)
        nodes(f)%a = args
        call parse_block(f, stop_at)
        call normalize_spec(f, args)
        if (stop_at == S_CONTAINS) then
            if (internal_depth > 0) &
                call error_here('an internal procedure cannot contain procedures of its own')
            call parse_internals(f)
            stop_at = block_end()
        end if
        if (stop_at /= S_END_PROCEDURE .and. stop_at /= S_END) then
            if (stop_at == S_END_FUNCTION .or. stop_at == S_END_SUBROUTINE) &
                call error_here('expected END PROCEDURE')
            call stray_end(stop_at)
        end if
        nodes(f)%end_line = cur_line()
        if (is_word(0, 'endprocedure')) then
            p = p + 1
        else
            p = p + 1
            if (is_word(0, 'procedure')) p = p + 1
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= fname) call error_here('END PROCEDURE name "'//tx(0)//'" does not match "'//fname//'"')
            p = p + 1
        end if
        call expect_eos()
        call resolve_formats(d0, r0)
    end function parse_separate_procedure

    ! ------------------------------------------------------------ submodules
    !> Each submodule merged into its ancestor module (parents before their
    !> children), and the separate module procedures (of submodules or of a
    !> module itself) completed from their interface bodies, so that later
    !> stages see ordinary modules and module procedures:
    !> - MODULE PROCEDURE f gets the header (dummies, result, prefix) and the
    !>   declarations of its interface body, copied; a MODULE FUNCTION or
    !>   MODULE SUBROUTINE definition keeps its own. The interface body goes
    !>   (in a named generic interface, its name stays).
    !> - A submodule's procedures join the module's, with the submodule's USE
    !>   statements at their start (a submodule may use a module that uses
    !>   its ancestor: procedure bodies are compiled after every module's
    !>   specification part). Its declarations join the module's, PRIVATE (and
    !>   its USE statements, if it has declarations); its other procedures
    !>   are PRIVATE too.
    subroutine merge_submodules(root)
        integer, value :: root
        integer :: i, u, m, nsub, progress
        logical, allocatable :: done(:)
        integer, allocatable :: keep(:)
        nsub = 0
        do i = 1, nkids(root)
            if (is_submodule(kid(root, i))) nsub = nsub + 1
        end do
        if (nsub > 0) then
            allocate (done(nkids(root)))
            done = .false.
            do
                progress = 0
                do i = 1, nkids(root)
                    u = kid(root, i)
                    if (.not. is_submodule(u) .or. done(i)) cycle
                    if (nodes(u)%b /= 0) then
                        ! (After its parent submodule.)
                        if (.not. parent_done(nodes(nodes(u)%b)%name, nodes(nodes(u)%a)%name)) cycle
                    end if
                    m = module_named(nodes(nodes(u)%a)%name)
                    if (m == 0) call die(nodes(u)%line, nodes(u)%col, 'the ancestor module "'// &
                                         nodes(nodes(u)%a)%name//'" of submodule "'//nodes(u)%name// &
                                         '" is not in the program', EXIT_SOURCE_ERROR)
                    call merge_one(u, m)
                    done(i) = .true.
                    progress = progress + 1
                end do
                if (progress == 0) exit
            end do
            do i = 1, nkids(root)
                u = kid(root, i)
                if (is_submodule(u) .and. .not. done(i)) &
                    call die(nodes(u)%line, nodes(u)%col, 'the parent submodule "'//nodes(nodes(u)%b)%name// &
                             '" of submodule "'//nodes(u)%name//'" is not in the program', EXIT_SOURCE_ERROR)
            end do
            ! The submodules leave the program's units.
            allocate (keep(nkids(root) - nsub))
            m = 0
            do i = 1, nkids(root)
                if (is_submodule(kid(root, i))) cycle
                m = m + 1
                keep(m) = kid(root, i)
            end do
            nodes(root)%kids = keep
            nodes(root)%nk = size(keep)
        end if
        ! Separate module procedures defined in their own module.
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_MODULE) call complete_separate(u, u)
        end do
    contains
        logical function is_submodule(x)
            integer, value :: x
            is_submodule = nodes(x)%kind == N_MODULE .and. nodes(x)%op == 1
        end function is_submodule

        integer function module_named(nm) result(mm)
            character(*), intent(in) :: nm
            integer :: q
            mm = 0
            do q = 1, nkids(root)
                if (nodes(kid(root, q))%kind == N_MODULE .and. nodes(kid(root, q))%op == 0 .and. &
                    nodes(kid(root, q))%name == nm) mm = kid(root, q)
            end do
        end function module_named

        logical function parent_done(pname, aname) result(yes)
            character(*), intent(in) :: pname, aname
            integer :: q
            yes = .false.
            do q = 1, nkids(root)
                if (.not. is_submodule(kid(root, q))) cycle
                if (nodes(kid(root, q))%name == pname .and. nodes(nodes(kid(root, q))%a)%name == aname) &
                    yes = done(q)
            end do
        end function parent_done
    end subroutine merge_submodules

    !> Submodule s into module m.
    subroutine merge_one(s, m)
        integer, value :: s, m
        integer :: j, k, x, uses, acc, list
        logical :: has_decls
        ! Its USE statements (for its procedures, and its declarations).
        uses = new_node(N_ARGLIST, nodes(s)%line, nodes(s)%col)
        has_decls = .false.
        do j = 1, nkids(s)
            x = kid(s, j)
            if (nodes(x)%kind == N_USE) call add_kid(uses, x)
            if (nodes(x)%kind == N_DECL .or. nodes(x)%kind == N_TYPEDEF .or. nodes(x)%kind == N_ENUM_TYPE) &
                has_decls = .true.
        end do
        ! Its declarations, PRIVATE, before the module's procedures.
        acc = new_node(N_ACCESS, nodes(s)%line, nodes(s)%col)
        nodes(acc)%ival = 1
        do j = 1, nkids(s)
            x = kid(s, j)
            select case (nodes(x)%kind)
            case (N_USE)
                if (has_decls) call insert_spec(m, x, .true.)
            case (N_FUNCTION, N_IMPLICIT_NONE, N_ACCESS)
            case (N_DECL)
                nodes(x)%ival = ior(nodes(x)%ival, int(DECL_PRIVATE, kind=i8))
                call insert_spec(m, x, .false.)
            case (N_TYPEDEF)
                nodes(x)%ival = 1
                call insert_spec(m, x, .false.)
            case (N_INTERFACE)
                if (len(nodes(x)%name) > 0) call add_name(acc, nodes(x)%name, x)
                call insert_spec(m, x, .false.)
            case (N_ENUM_TYPE)
                nodes(x)%ival = 1
                do k = 1, nkids(x)
                    call add_name(acc, nodes(kid(x, k))%name, x)
                end do
                call insert_spec(m, x, .false.)
            case default
                call insert_spec(m, x, .false.)
            end select
        end do
        ! Its procedures, after the module's.
        do j = 1, nkids(s)
            x = kid(s, j)
            if (nodes(x)%kind /= N_FUNCTION) cycle
            nodes(x)%ival = ior(nodes(x)%ival, int(FN_FROMSUB, kind=i8))
            call prepend_uses(x, uses)
            if (iand(nodes(x)%ival, int(FN_MODULE + FN_MODPROC, kind=i8)) == 0) &
                call add_name(acc, nodes(x)%name, x)
            call add_kid(m, x)
        end do
        if (nkids(acc) > 0) call insert_spec(m, acc, .false.)
        call complete_separate(m, s)
        ! The module keeps its submodules (for a backend copying it as written).
        list = nodes(m)%d
        if (list == 0) then
            list = new_node(N_ARGLIST, nodes(m)%line, nodes(m)%col)
            nodes(m)%d = list
        end if
        call add_kid(list, s)
    contains
        subroutine add_name(a, name, at)
            integer, value :: a, at
            character(*), intent(in) :: name
            integer :: v
            v = new_node(N_NAME, nodes(at)%line, nodes(at)%col)
            nodes(v)%name = name
            call add_kid(a, v)
        end subroutine add_name
    end subroutine merge_one

    !> Statement x into the specification part of module m: a USE statement
    !> after its USE statements, anything else before its first procedure.
    subroutine insert_spec(m, x, is_use)
        integer, value :: m, x
        logical, intent(in) :: is_use
        integer :: j, at
        integer, allocatable :: k(:)
        at = nkids(m) + 1
        do j = 1, nkids(m)
            if (is_use) then
                if (nodes(kid(m, j))%kind /= N_USE) then
                    at = j
                    exit
                end if
            else if (nodes(kid(m, j))%kind == N_FUNCTION) then
                at = j
                exit
            end if
        end do
        allocate (k(nkids(m) + 1))
        k(1:at - 1) = nodes(m)%kids(1:at - 1)
        k(at) = x
        k(at + 1:) = nodes(m)%kids(at:nkids(m))
        nodes(m)%kids = k
        nodes(m)%nk = size(k)
    end subroutine insert_spec

    !> Copies of the USE statements uses at the start of procedure f.
    subroutine prepend_uses(f, uses)
        integer, value :: f, uses
        integer :: j, c
        integer, allocatable :: k(:)
        if (nkids(uses) == 0) return
        allocate (k(nkids(uses) + nkids(f)))
        do j = 1, nkids(uses)
            c = clone(kid(uses, j))
            ! (c = 1: from a submodule; see sf_ast.)
            nodes(c)%c = 1
            k(j) = c
        end do
        k(nkids(uses) + 1:) = nodes(f)%kids(1:nkids(f))
        nodes(f)%kids = k
        nodes(f)%nk = size(k)
    end subroutine prepend_uses

    !> The separate module procedures among the procedures of module m (from
    !> submodule s, or of m itself when s = m): each completed from its
    !> interface body in m, which goes.
    subroutine complete_separate(m, s)
        integer, value :: m, s
        integer :: j, f, ib, blk
        integer, allocatable :: procs(:)
        ! (The procedures listed first: an emptied interface block leaves m.)
        procs = [integer ::]
        do j = 1, nkids(m)
            if (nodes(kid(m, j))%kind == N_FUNCTION) procs = [procs, kid(m, j)]
        end do
        do j = 1, size(procs)
            f = procs(j)
            if (iand(nodes(f)%ival, int(FN_MODULE + FN_MODPROC, kind=i8)) == 0) cycle
            call find_body(m, nodes(f)%name, blk, ib)
            if (ib == 0) then
                if (s /= m .and. iand(nodes(f)%ival, int(FN_FROMSUB, kind=i8)) == 0) cycle
                call die(nodes(f)%line, nodes(f)%col, 'separate module procedure "'//nodes(f)%name// &
                         '" has no interface body (MODULE FUNCTION or MODULE SUBROUTINE) in module "'// &
                         nodes(m)%name//'"', EXIT_SOURCE_ERROR)
            end if
            if (iand(nodes(f)%ival, int(FN_MODPROC, kind=i8)) /= 0) call take_interface(f, ib)
            nodes(f)%ival = ior(iand(nodes(f)%ival, int(not(FN_MODULE + FN_MODPROC), kind=i8)), int(FN_SEPARATE, kind=i8))
            call remove_body(blk, ib, m)
        end do
    end subroutine complete_separate

    !> The interface body named name (with the MODULE prefix) in module m:
    !> its interface block and node, or 0.
    subroutine find_body(m, name, blk, ib)
        integer, value :: m
        character(*), intent(in) :: name
        integer, intent(out) :: blk, ib
        integer :: j, k, x
        blk = 0
        ib = 0
        do j = 1, nkids(m)
            x = kid(m, j)
            if (nodes(x)%kind /= N_INTERFACE) cycle
            do k = 1, nkids(x)
                if (nodes(kid(x, k))%kind /= N_FUNCTION) cycle
                if (nodes(kid(x, k))%name /= name) cycle
                if (iand(nodes(kid(x, k))%ival, int(FN_MODULE, kind=i8)) == 0) cycle
                blk = x
                ib = kid(x, k)
                return
            end do
        end do
    end subroutine find_body

    !> MODULE PROCEDURE f: the header and declarations of interface body ib
    !> (copied), then f's own statements.
    subroutine take_interface(f, ib)
        integer, value :: f, ib
        integer :: j, n, c, nu
        integer, allocatable :: k(:)
        nodes(f)%op = nodes(ib)%op
        c = clone(nodes(ib)%a)
        nodes(f)%a = c
        c = clone(nodes(ib)%b)
        nodes(f)%b = c
        nodes(f)%c = nodes(ib)%c
        c = clone(nodes(ib)%d)
        nodes(f)%d = c
        nodes(f)%ival = ior(iand(nodes(f)%ival, int(FN_FROMSUB, kind=i8)), &
                            iand(nodes(ib)%ival, int(FN_PURE + FN_ELEMENTAL + FN_RECURSIVE + FN_IMPURE, kind=i8)))
        ! USE statements first: f's (from its submodule, say), then the body's.
        n = nkids(f) + nkids(ib)
        allocate (k(n))
        nu = 0
        do j = 1, nkids(f)
            if (nodes(kid(f, j))%kind == N_USE) then
                nu = nu + 1
                k(nu) = kid(f, j)
            end if
        end do
        do j = 1, nkids(ib)
            if (nodes(kid(ib, j))%kind == N_USE) then
                nu = nu + 1
                c = clone(kid(ib, j))
                k(nu) = c
            end if
        end do
        do j = 1, nkids(ib)
            if (nodes(kid(ib, j))%kind /= N_USE) then
                nu = nu + 1
                c = clone(kid(ib, j))
                k(nu) = c
            end if
        end do
        do j = 1, nkids(f)
            if (nodes(kid(f, j))%kind /= N_USE) then
                nu = nu + 1
                k(nu) = kid(f, j)
            end if
        end do
        nodes(f)%kids = k(1:nu)
        nodes(f)%nk = nu
    end subroutine take_interface

    !> Interface body ib leaves its block blk (in a named generic interface,
    !> its name stays as a specific procedure; an unnamed block left empty
    !> goes from module m).
    subroutine remove_body(blk, ib, m)
        integer, value :: blk, ib, m
        integer :: j, n, v
        integer, allocatable :: k(:)
        if (len(nodes(blk)%name) > 0) then
            v = new_node(N_NAME, nodes(ib)%line, nodes(ib)%col)
            nodes(v)%name = nodes(ib)%name
            do j = 1, nkids(blk)
                if (nodes(blk)%kids(j) == ib) nodes(blk)%kids(j) = v
            end do
            return
        end if
        allocate (k(nkids(blk)))
        n = 0
        do j = 1, nkids(blk)
            if (kid(blk, j) == ib) cycle
            n = n + 1
            k(n) = kid(blk, j)
        end do
        nodes(blk)%kids = k(1:n)
        nodes(blk)%nk = n
        if (n > 0) return
        deallocate (k)
        allocate (k(nkids(m)))
        n = 0
        do j = 1, nkids(m)
            if (kid(m, j) == blk) cycle
            n = n + 1
            k(n) = kid(m, j)
        end do
        nodes(m)%kids = k(1:n)
        nodes(m)%nk = n
    end subroutine remove_body

    !> A deep copy of the tree at n (0 for none).
    recursive integer function clone(n) result(c)
        integer, value :: n
        integer :: j, x
        c = 0
        if (n == 0) return
        c = new_node(nodes(n)%kind, nodes(n)%line, nodes(n)%col)
        nodes(c) = nodes(n)
        x = clone(nodes(n)%a)
        nodes(c)%a = x
        x = clone(nodes(n)%b)
        nodes(c)%b = x
        ! (In N_TYPEDEF and N_FUNCTION, c is a flag or a base type, not a node.)
        if (nodes(n)%kind /= N_TYPEDEF .and. nodes(n)%kind /= N_FUNCTION) then
            x = clone(nodes(n)%c)
            nodes(c)%c = x
        end if
        x = clone(nodes(n)%d)
        nodes(c)%d = x
        x = clone(nodes(n)%branches)
        nodes(c)%branches = x
        do j = 1, nkids(n)
            x = clone(kid(n, j))
            nodes(c)%kids(j) = x
        end do
    end function clone

    !> [PURE | ELEMENTAL] [type] FUNCTION name (dummies) [RESULT (r)], body, END [FUNCTION [name]].
    recursive integer function parse_function() result(f)
        integer :: flags, base, kexpr, args, d, r, stop_at, line, col, ka, la, lf, d0, r0
        character(:), allocatable :: fname, what
        logical :: is_sub, impure, close_type
        d0 = nfmt_defs
        r0 = nfmt_refs
        line = cur_line()
        col = cur_col()
        flags = 0
        base = 0
        kexpr = 0
        is_sub = .false.
        impure = .false.
        close_type = .false.
        do
            if (close_type .and. is_op(0, ')')) then
                ! (The ) of TYPE(intrinsic-type-spec), after the type.)
                p = p + 1
                close_type = .false.
            end if
            if (tk(0) /= T_NAME) call error_here('expected FUNCTION or SUBROUTINE'//found())
            select case (tx(0))
            case ('pure')
                call std_require(1995, 'PURE', cur_line(), cur_col())
                flags = ior(flags, FN_PURE)
                p = p + 1
            case ('simple')
                call std_require(2023, 'SIMPLE', cur_line(), cur_col())
                flags = ior(flags, FN_PURE + FN_SIMPLE)
                p = p + 1
            case ('elemental')
                call std_require(1995, 'ELEMENTAL', cur_line(), cur_col())
                flags = ior(flags, FN_ELEMENTAL)
                p = p + 1
            case ('impure')
                call std_require(2008, 'IMPURE', cur_line(), cur_col())
                impure = .true.
                flags = ior(flags, FN_IMPURE)
                p = p + 1
            case ('recursive')
                flags = ior(flags, FN_RECURSIVE)
                p = p + 1
            case ('non_recursive')
                p = p + 1
            case ('module')
                ! A separate module procedure, for a submodule.
                call std_require(2008, 'separate module procedures', cur_line(), cur_col())
                flags = ior(flags, FN_MODULE)
                p = p + 1
            case ('subroutine')
                is_sub = .true.
                p = p + 1
                exit
            case ('integer', 'real', 'logical', 'double', 'doubleprecision', 'complex', 'doublecomplex')
                if (base /= 0) call error_here('the function type is given twice')
                select case (tx(0))
                case ('integer'); base = BASE_INTEGER
                case ('real'); base = BASE_REAL
                case ('logical'); base = BASE_LOGICAL
                case ('complex'); base = BASE_COMPLEX
                case ('doublecomplex'); base = BASE_DCOMPLEX
                case default; base = BASE_DOUBLE
                end select
                if (is_word(0, 'double')) then
                    p = p + 1
                    if (is_word(0, 'complex')) then
                        base = BASE_DCOMPLEX
                    else if (.not. is_word(0, 'precision')) then
                        call error_here('expected PRECISION or COMPLEX after DOUBLE')
                    end if
                end if
                p = p + 1
                if (base /= BASE_DOUBLE .and. base /= BASE_DCOMPLEX .and. is_op(0, '*')) then
                    kexpr = star_kind(base)
                else if (base /= BASE_DOUBLE .and. base /= BASE_DCOMPLEX .and. is_op(0, '(')) then
                    p = p + 1
                    if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                    kexpr = parse_expr()
                    call expect_op(')')
                end if
            case ('character', 'type')
                ! The type is held in a node: name = derived type, a = kind,
                ! b = CHARACTER length, ival = length flags.
                if (base /= 0) call error_here('the function type is given twice')
                if (tx(0) == 'type' .and. is_op(1, '(') .and. tk(2) == T_NAME) then
                    if (any(tx(2) == [character(15) :: 'integer', 'real', 'logical', 'character', 'complex', &
                                      'double', 'doubleprecision', 'doublecomplex'])) then
                        ! TYPE(intrinsic-type-spec) (F2008): TYPE(INTEGER) is INTEGER.
                        call std_require(2008, 'TYPE(intrinsic-type-spec)', cur_line(), cur_col())
                        p = p + 2
                        close_type = .true.
                        cycle
                    end if
                end if
                kexpr = new_node(N_NAME, cur_line(), cur_col())
                if (tx(0) == 'type') then
                    base = BASE_DERIVED
                    p = p + 1
                    call expect_op('(')
                    nodes(kexpr)%name = expect_name('a type name')
                    if (is_op(0, '(')) call error_here('a function type with type parameters is not supported '// &
                                                       'yet; declare the result variable instead')
                    call expect_op(')')
                else
                    base = BASE_CHARACTER
                    p = p + 1
                    call parse_char_selector(ka, la, lf)
                    nodes(kexpr)%a = ka
                    nodes(kexpr)%b = la
                    nodes(kexpr)%ival = lf
                end if
            case ('class')
                call error_here('CLASS functions are not supported yet')
            case ('function')
                if (close_type) call error_here('expected ")" after the type of TYPE(...)')
                p = p + 1
                exit
            case default
                call error_here('expected FUNCTION or SUBROUTINE'//found())
            end select
        end do
        if (is_sub) then
            what = 'SUBROUTINE'
            if (base /= 0) call die(line, col, 'a subroutine has no type', EXIT_SOURCE_ERROR)
            if (impure .and. iand(flags, FN_PURE) /= 0) &
                call die(line, col, 'a subroutine cannot be both PURE (or SIMPLE) and IMPURE', EXIT_SOURCE_ERROR)
        else
            what = 'FUNCTION'
            if (impure .and. iand(flags, FN_PURE) /= 0) &
                call die(line, col, 'a function cannot be both PURE (or SIMPLE) and IMPURE', EXIT_SOURCE_ERROR)
        end if
        f = new_node(N_FUNCTION, line, col)
        if (is_sub) nodes(f)%op = 1
        fname = expect_name('a '//trim(merge('subroutine', 'function  ', is_sub))//' name')
        nodes(f)%name = fname
        nodes(f)%ival = flags
        nodes(f)%c = base
        nodes(f)%d = kexpr
        args = new_node(N_ARGLIST, cur_line(), cur_col())
        nodes(f)%a = args
        if (is_sub .and. tk(0) == T_EOS) then
            continue          ! SUBROUTINE name, with no argument list
        else
            call expect_op('(')
            if (.not. is_op(0, ')')) then
                do
                    if (is_op(0, '*')) call error_here('alternate returns are not supported')
                    d = new_node(N_NAME, cur_line(), cur_col())
                    nodes(d)%name = expect_name('a dummy argument name')
                    call add_kid(args, d)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
            end if
            call expect_op(')')
        end if
        ! RESULT(r) and BIND(C [, NAME=...]), in either order.
        do
            if (is_word(0, 'result')) then
                if (is_sub) call error_here('a subroutine has no RESULT')
                if (nodes(f)%b /= 0) call error_here('RESULT is given twice')
                p = p + 1
                call expect_op('(')
                r = new_node(N_NAME, cur_line(), cur_col())
                nodes(r)%name = expect_name('a result name')
                nodes(f)%b = r
                call expect_op(')')
            else if (is_word(0, 'bind')) then
                if (iand(int(nodes(f)%ival), FN_BIND) /= 0) call error_here('BIND is given twice')
                call parse_bind_spec()
                nodes(f)%ival = ior(int(nodes(f)%ival), FN_BIND)
                nodes(f)%modes = bind_name_expr
            else
                exit
            end if
        end do
        call expect_eos()
        call parse_block(f, stop_at)
        call normalize_spec(f, args)
        select case (stop_at)
        case (S_END)
        case (S_END_FUNCTION)
            if (is_sub) call error_here('expected END SUBROUTINE')
        case (S_END_SUBROUTINE)
            if (.not. is_sub) call error_here('expected END FUNCTION')
        case (S_CONTAINS)
            if (internal_depth > 0) &
                call error_here('an internal procedure cannot contain procedures of its own')
            call parse_internals(f)
            stop_at = block_end()
            if (stop_at == S_END_FUNCTION .and. is_sub) call error_here('expected END SUBROUTINE')
            if (stop_at == S_END_SUBROUTINE .and. .not. is_sub) call error_here('expected END FUNCTION')
            if (stop_at /= S_END .and. stop_at /= S_END_FUNCTION .and. stop_at /= S_END_SUBROUTINE) &
                call error_here('expected END '//what)
        case (S_END_PROGRAM, S_END_MODULE)
            call error_here('expected END '//what)
        case default
            call stray_end(stop_at)
        end select
        nodes(f)%end_line = cur_line()
        if (is_word(0, 'endfunction') .or. is_word(0, 'endsubroutine')) then
            p = p + 1
        else
            p = p + 1
            if (is_word(0, 'function') .or. is_word(0, 'subroutine')) p = p + 1
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= fname) call error_here('END '//what//' name "'//tx(0)//'" does not match "'//fname//'"')
            p = p + 1
        end if
        call expect_eos()
        call resolve_formats(d0, r0)
    end function parse_function

    ! ---------------------------------------------------------------- tokens
    integer function tk(offset)
        integer, value :: offset
        tk = tl%kind(min(p + offset, tl%n))
    end function tk

    function tx(offset) result(s)
        integer, value :: offset
        character(:), allocatable :: s
        s = tl%str(min(p + offset, tl%n))
    end function tx

    logical function is_op(offset, text)
        integer, value :: offset
        character(*), intent(in) :: text
        is_op = tk(offset) == T_OP
        if (is_op) is_op = tx(offset) == text
    end function is_op

    logical function is_word(offset, text)
        integer, value :: offset
        character(*), intent(in) :: text
        is_word = tk(offset) == T_NAME
        if (is_word) is_word = tx(offset) == text
    end function is_word

    integer function cur_line()
        cur_line = tl%line(min(p, tl%n))
    end function cur_line

    integer function cur_col()
        cur_col = tl%col(min(p, tl%n))
    end function cur_col

    subroutine error_here(msg)
        character(*), intent(in) :: msg
        call die(cur_line(), cur_col(), msg, EXIT_SOURCE_ERROR)
    end subroutine error_here

    subroutine expect_op(text)
        character(*), intent(in) :: text
        if (.not. is_op(0, text)) call error_here('expected "'//text//'"'//found())
        p = p + 1
    end subroutine expect_op

    function expect_name(what) result(s)
        character(*), intent(in) :: what
        character(:), allocatable :: s
        if (tk(0) /= T_NAME) call error_here('expected '//what//found())
        s = tx(0)
        p = p + 1
    end function expect_name

    !> `-std`: the standard of statement kw (the word after it at 1).
    subroutine std_statement(kw)
        character(*), intent(in) :: kw
        integer :: l, c
        l = cur_line()
        c = cur_col()
        select case (kw)
        case ('forall'); call std_require(1995, 'FORALL', l, c)
        case ('class'); call std_require(2003, 'CLASS', l, c)
        case ('procedure')
            if (is_op(1, '(')) call std_require(2003, 'a PROCEDURE declaration', l, c)
        case ('typeof', 'classof'); call std_require(2023, 'TYPEOF and CLASSOF', l, c)
        case ('select')
            if (is_word(1, 'type')) call std_require(2003, 'SELECT TYPE', l, c)
            if (is_word(1, 'rank')) call std_require(2018, 'SELECT RANK', l, c)
        case ('selecttype'); call std_require(2003, 'SELECT TYPE', l, c)
        case ('selectrank'); call std_require(2018, 'SELECT RANK', l, c)
        case ('do')
            if (is_word(1, 'concurrent')) call std_require(2008, 'DO CONCURRENT', l, c)
        case ('block')
            if (tk(1) == T_EOS) call std_require(2008, 'the BLOCK construct', l, c)
        case ('associate'); call std_require(2003, 'ASSOCIATE', l, c)
        case ('critical'); call std_require(2008, 'CRITICAL', l, c)
        case ('sync', 'syncall', 'syncimages', 'syncmemory'); call std_require(2008, 'SYNC statements', l, c)
        case ('lock', 'unlock'); call std_require(2008, 'LOCK and UNLOCK', l, c)
        case ('event'); call std_require(2018, 'EVENT POST and EVENT WAIT', l, c)
        case ('enum'); call std_require(2003, 'ENUM, BIND(C)', l, c)
        case ('enumeration'); call std_require(2023, 'enumeration types', l, c)
        case ('error', 'errorstop'); call std_require(2008, 'ERROR STOP', l, c)
        case ('flush'); call std_require(2003, 'FLUSH', l, c)
        case ('wait'); call std_require(2003, 'WAIT', l, c)
        case ('import'); call std_require(2003, 'IMPORT', l, c)
        case ('abstract'); call std_require(2003, 'ABSTRACT INTERFACE', l, c)
        case ('value', 'volatile', 'protected', 'asynchronous', 'bind')
            call std_require(2003, 'the '//upper_kw(kw)//' statement', l, c)
        case ('contiguous'); call std_require(2008, 'the CONTIGUOUS statement', l, c)
        case ('doublecomplex'); call std_extension('DOUBLE COMPLEX', l, c)
        case ('double')
            if (is_word(1, 'complex')) call std_extension('DOUBLE COMPLEX', l, c)
        end select
    end subroutine std_statement

    !> `-std`: the standard of I/O specifier name.
    subroutine std_io_spec(name)
        character(*), intent(in) :: name
        integer :: l, c
        if (std_level == 0) return
        l = cur_line()
        c = cur_col()
        select case (name)
        case ('iomsg', 'decimal', 'round', 'sign', 'encoding', 'asynchronous', 'id', 'pending', 'pos', 'stream')
            call std_require(2003, upper_kw(name)//'=', l, c)
        case ('newunit')
            call std_require(2008, 'NEWUNIT=', l, c)
        case ('leading_zero')
            call std_require(2023, 'LEADING_ZERO=', l, c)
        end select
    end subroutine std_io_spec

    !> IMPLICIT type (letters) [, type (letters)] ..., after "implicit":
    !> INTEGER, REAL, DOUBLE PRECISION, COMPLEX, DOUBLE COMPLEX, LOGICAL, with
    !> a kind ((k), (kind=k) or *n), and CHARACTER.
    integer function parse_implicit(line, col) result(s)
        integer, value :: line, col
        integer :: base, kexpr, j, depth, la, lf, r
        character(:), allocatable :: w, first, last
        logical :: wrapped
        s = new_node(N_IMPLICIT_NONE, line, col)
        nodes(s)%ival = IMPLICIT_MAP
        do
            w = expect_name('a type, as in IMPLICIT REAL (A-H)')
            ! TYPE(intrinsic-type-spec) (F2008): TYPE(INTEGER) is INTEGER.
            wrapped = .false.
            if (w == 'type' .and. is_op(0, '(') .and. tk(1) == T_NAME) wrapped = any(tx(1) == [character(15) :: &
                'integer', 'real', 'logical', 'complex', 'character', 'double', 'doubleprecision', 'doublecomplex'])
            if (wrapped) then
                call std_require(2008, 'TYPE(intrinsic-type-spec)', cur_line(), cur_col())
                p = p + 1
                w = expect_name('an intrinsic type')
            end if
            select case (w)
            case ('integer'); base = BASE_INTEGER
            case ('real'); base = BASE_REAL
            case ('logical'); base = BASE_LOGICAL
            case ('complex'); base = BASE_COMPLEX
            case ('character'); base = BASE_CHARACTER
            case ('doubleprecision'); base = BASE_DOUBLE
            case ('doublecomplex'); base = BASE_DCOMPLEX
            case ('double')
                if (is_word(0, 'precision')) then
                    base = BASE_DOUBLE
                else if (is_word(0, 'complex')) then
                    base = BASE_DCOMPLEX
                else
                    call error_here('expected PRECISION or COMPLEX after DOUBLE')
                end if
                p = p + 1
            case default
                call error_here('IMPLICIT '//upper_kw(w)//' is not supported; IMPLICIT takes INTEGER, REAL, '// &
                                'DOUBLE PRECISION, COMPLEX, DOUBLE COMPLEX, LOGICAL or CHARACTER')
            end select
            kexpr = 0
            if (wrapped) then
                ! (Within TYPE( ), a "(" is the kind.)
                if (is_op(0, '*') .or. is_op(0, '(')) then
                    if (base == BASE_CHARACTER) then
                        call parse_char_selector(kexpr, la, lf)
                        kexpr = 0
                    else if (is_op(0, '*')) then
                        kexpr = star_kind(base)
                    else if (base /= BASE_DOUBLE .and. base /= BASE_DCOMPLEX) then
                        p = p + 1
                        if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                        kexpr = parse_expr()
                        call expect_op(')')
                    end if
                end if
                call expect_op(')')
            else if (is_op(0, '*')) then
                if (base == BASE_CHARACTER) then
                    call parse_char_selector(kexpr, la, lf)
                    kexpr = 0
                else
                    kexpr = star_kind(base)
                end if
            else if (is_op(0, '(')) then
                ! A kind, if another "(" follows its ")": REAL(8) (A-H).
                depth = 0
                j = 0
                do
                    if (tk(j) == T_EOS) exit
                    if (is_op(j, '(')) depth = depth + 1
                    if (is_op(j, ')')) depth = depth - 1
                    if (depth == 0) exit
                    j = j + 1
                end do
                if (is_op(j + 1, '(')) then
                    if (base == BASE_CHARACTER) then
                        call parse_char_selector(kexpr, la, lf)
                        kexpr = 0
                    else
                        p = p + 1
                        if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                        kexpr = parse_expr()
                        call expect_op(')')
                    end if
                end if
            end if
            call expect_op('(')
            do
                first = expect_name('a letter')
                last = first
                if (is_op(0, '-')) then
                    p = p + 1
                    last = expect_name('a letter')
                end if
                if (len(first) /= 1 .or. len(last) /= 1) call error_here('IMPLICIT takes single letters, as in (A-H)')
                if (last < first) call error_here('the letters of a range must be in order, as in (A-H)')
                r = new_node(N_NAME, line, col)
                nodes(r)%name = first//last
                nodes(r)%op = base
                nodes(r)%a = kexpr
                call add_kid(s, r)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
    end function parse_implicit

    !> The kind of a type written TYPE*n (at "*"): an N_INT node.
    integer function star_kind(base) result(k)
        integer, value :: base
        integer :: n
        character(16) :: buf
        call std_extension('the "*n" form of a type, as in REAL*8,', cur_line(), cur_col())
        p = p + 1
        if (tk(0) /= T_INT) call error_here('expected a size after "*", as in REAL*8'//found())
        k = new_node(N_INT, cur_line(), cur_col())
        n = int(lit_int(tx(0)))
        if (base == BASE_COMPLEX) then
            if (mod(n, 2) /= 0) call error_here('COMPLEX*'//tx(0)//' is not a size of COMPLEX')
            n = n/2
        end if
        write (buf, '(i0)') n
        nodes(k)%name = trim(buf)
        p = p + 1
    end function star_kind

    !> BIND(C) or BIND(C, NAME=expr), at "bind". (The name matters only to C
    !> code, which a program run by sfort does not have.)
    subroutine parse_bind_spec()
        integer :: e
        bind_name_expr = 0
        p = p + 1
        call expect_op('(')
        if (.not. is_word(0, 'c')) call error_here('expected BIND(C)'//found())
        p = p + 1
        if (is_op(0, ',')) then
            p = p + 1
            if (.not. is_word(0, 'name')) call error_here('expected NAME= in BIND(C, ...)'//found())
            p = p + 1
            call expect_op('=')
            e = parse_expr()
            bind_name_expr = e
        end if
        call expect_op(')')
    end subroutine parse_bind_spec

    subroutine expect_eos()
        if (tk(0) /= T_EOS) call error_here('unexpected text at end of statement'//found())
        p = p + 1
    end subroutine expect_eos

    function found() result(s)
        character(:), allocatable :: s
        select case (tk(0))
        case (T_EOS); s = ', found end of statement'
        case (T_EOF); s = ', found end of file'
        case (T_STR, T_CKIND); s = ', found a character literal'
        case (T_BOZ); s = ', found a BOZ literal constant'
        case default; s = ', found "'//tx(0)//'"'
        end select
    end function found

    subroutine skip_eos()
        do while (tk(0) == T_EOS)
            p = p + 1
        end do
    end subroutine skip_eos

    ! ---------------------------------------------------------------- program
    !> A main program: the optional PROGRAM statement, the specification part,
    !> the statements, internal procedures after CONTAINS, and END [PROGRAM
    !> [name]].
    integer function parse_program() result(root)
        character(:), allocatable :: pname, ename
        integer :: stop_at, d0, r0
        d0 = nfmt_defs
        r0 = nfmt_refs
        call skip_eos()
        root = new_node(N_PROGRAM, cur_line(), cur_col())
        pname = ''
        if (is_word(0, 'program') .and. tk(1) == T_NAME) then
            p = p + 1
            pname = expect_name('a program name')
            call expect_eos()
        end if
        nodes(root)%name = pname
        call parse_block(root, stop_at)
        call normalize_spec(root, 0)
        if (stop_at == S_CONTAINS) then
            call parse_internals(root)
            stop_at = block_end()
            if (stop_at /= S_END_PROGRAM .and. stop_at /= S_END) call error_here('expected END PROGRAM')
        end if
        if (stop_at /= S_END_PROGRAM .and. stop_at /= S_END) call stray_end(stop_at)
        ! END [PROGRAM [name]]
        nodes(root)%end_line = cur_line()
        if (is_word(0, 'endprogram')) then
            p = p + 1
        else
            p = p + 1
            if (is_word(0, 'program')) p = p + 1
        end if
        if (tk(0) == T_NAME) then
            ename = tx(0)
            if (ename /= pname) call error_here('END PROGRAM name "'//ename//'" does not match "'//pname//'"')
            p = p + 1
        end if
        call expect_eos()
        call resolve_formats(d0, r0)
    end function parse_program

    !> After CONTAINS in a program or procedure: its internal procedures, up to
    !> the END of the host, as an N_CONTAINS kid of the host.
    recursive subroutine parse_internals(host)
        integer, value :: host
        integer :: c, f, b, lbl
        c = new_node(N_CONTAINS, cur_line(), cur_col())
        p = p + 1
        call expect_eos()
        internal_depth = internal_depth + 1
        lbl = 0
        do
            call skip_eos()
            if (tk(0) == T_EOF) call error_here('unexpected end of file after CONTAINS')
            ! (The host's END may have a label, as in 99 END PROGRAM x: a
            ! branch to it ends the host.)
            if (tk(0) == T_INT) lbl = read_label()
            b = block_end()
            if (b == S_END .or. b == S_END_PROGRAM .or. b == S_END_FUNCTION .or. b == S_END_SUBROUTINE .or. &
                b == S_END_MODULE .or. b == S_END_PROCEDURE) exit
            lbl = 0
            if (is_word(0, 'module')) call error_here('a module cannot be inside a program or procedure')
            f = parse_function()
            call add_kid(c, f)
        end do
        internal_depth = internal_depth - 1
        if (lbl /= 0) call add_stmt(host, 0, lbl)
        call add_kid(host, c)
    end subroutine parse_internals

    !> BLOCK DATA [name], specification statements, END [BLOCK DATA [name]]:
    !> an external subroutine that is never called (named "block data" and
    !> a number), whose DATA statements give COMMON objects their initial
    !> values.
    integer function parse_block_data() result(f)
        integer :: line, col, args, stop_at, q
        character(:), allocatable :: bname
        character(len=12) :: num
        line = cur_line()
        col = cur_col()
        if (is_word(0, 'blockdata')) then
            p = p + 1
        else
            p = p + 2
        end if
        bname = ''
        if (tk(0) == T_NAME) then
            bname = tx(0)
            p = p + 1
        end if
        call expect_eos()
        f = new_node(N_FUNCTION, line, col)
        nodes(f)%op = 1
        nblock_data = nblock_data + 1
        write (num, '(i0)') nblock_data
        nodes(f)%name = 'block data '//trim(num)
        if (len(bname) > 0) then
            q = new_node(N_NAME, line, col)
            nodes(q)%name = bname
            nodes(f)%modes = q
        end if
        args = new_node(N_ARGLIST, line, col)
        nodes(f)%a = args
        call parse_block(f, stop_at)
        call normalize_spec(f, args)
        if (stop_at /= S_END .and. stop_at /= S_END_BLOCK) call error_here('expected END BLOCK DATA')
        do q = 1, nkids(f)
            select case (nodes(kid(f, q))%kind)
            case (N_USE, N_IMPLICIT_NONE, N_DECL, N_TYPEDEF, N_ACCESS, N_ATTR, N_DATA, N_EQUIV, N_COMMON)
            case default
                call die(nodes(kid(f, q))%line, nodes(kid(f, q))%col, &
                         'BLOCK DATA can only have specification statements', EXIT_SOURCE_ERROR)
            end select
        end do
        nodes(f)%end_line = cur_line()
        ! END, END BLOCK DATA, END BLOCKDATA, ENDBLOCK DATA, ENDBLOCKDATA.
        if (is_word(0, 'endblockdata')) then
            p = p + 1
        else if (is_word(0, 'endblock')) then
            p = p + 1
            if (is_word(0, 'data')) p = p + 1
        else
            p = p + 1
            if (is_word(0, 'blockdata')) then
                p = p + 1
            else if (is_word(0, 'block')) then
                p = p + 1
                if (.not. is_word(0, 'data')) call error_here('expected END BLOCK DATA')
                p = p + 1
            end if
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= bname) call error_here('END BLOCK DATA name "'//tx(0)//'" does not match "'//bname//'"')
            p = p + 1
        end if
        call expect_eos()
    end function parse_block_data

    !> Which statement that ends or divides a block (END DO, ELSE, CASE, END
    !> SUBROUTINE, ...) the current one is, as an S_ code; S_NONE if it is
    !> none of them.
    integer function block_end()
        block_end = S_NONE
        if (tk(0) /= T_NAME .or. is_op(1, '=')) return
        ! (An assignment to an element of an array named END, as old code has:
        ! END(1) = B.)
        if (is_op(1, '(')) then
            if (is_op(after_parens(1), '=')) return
        end if
        select case (tx(0))
        case ('end')
            if (is_word(1, 'do')) then
                block_end = S_END_DO
            else if (is_word(1, 'if')) then
                block_end = S_END_IF
            else if (is_word(1, 'program')) then
                block_end = S_END_PROGRAM
            else if (tk(1) == T_EOS) then
                block_end = S_END
            else if (is_word(1, 'function')) then
                block_end = S_END_FUNCTION
            else if (is_word(1, 'subroutine')) then
                block_end = S_END_SUBROUTINE
            else if (is_word(1, 'module')) then
                block_end = S_END_MODULE
            else if (is_word(1, 'select')) then
                block_end = S_END_SELECT
            else if (is_word(1, 'type')) then
                block_end = S_END_TYPE
            else if (is_word(1, 'where')) then
                block_end = S_END_WHERE
            else if (is_word(1, 'interface')) then
                block_end = S_END_INTERFACE
            else if (is_word(1, 'block') .or. is_word(1, 'blockdata')) then
                block_end = S_END_BLOCK
            else if (is_word(1, 'critical')) then
                block_end = S_END_CRITICAL
            else if (is_word(1, 'associate')) then
                block_end = S_END_ASSOCIATE
            else if (is_word(1, 'forall')) then
                block_end = S_END_FORALL
            else if (is_word(1, 'procedure')) then
                block_end = S_END_PROCEDURE
            else if (is_word(1, 'submodule')) then
                block_end = S_END_SUBMODULE
            else
                call error_here('END '//tx(1)//' is not supported yet')
            end if
        case ('endprogram'); block_end = S_END_PROGRAM
        case ('endfunction'); block_end = S_END_FUNCTION
        case ('endsubroutine'); block_end = S_END_SUBROUTINE
        case ('endselect'); block_end = S_END_SELECT
        case ('endtype'); block_end = S_END_TYPE
        case ('endwhere'); block_end = S_END_WHERE
        case ('endinterface'); block_end = S_END_INTERFACE
        case ('endblock', 'endblockdata'); block_end = S_END_BLOCK
        case ('endcritical'); block_end = S_END_CRITICAL
        case ('endassociate'); block_end = S_END_ASSOCIATE
        case ('endforall'); block_end = S_END_FORALL
        case ('elsewhere'); block_end = S_ELSEWHERE
        case ('case')
            if (is_op(1, '(') .or. is_word(1, 'default')) block_end = S_CASE
        case ('type')
            if (is_word(1, 'is') .and. is_op(2, '(')) block_end = S_GUARD
        case ('class')
            if ((is_word(1, 'is') .and. is_op(2, '(')) .or. (is_word(1, 'default') .and. tk(2) /= T_NAME)) &
                block_end = S_GUARD
        case ('typeis', 'classis')
            if (is_op(1, '(')) block_end = S_GUARD
        case ('classdefault')
            block_end = S_GUARD
        case ('endmodule'); block_end = S_END_MODULE
        case ('endprocedure'); block_end = S_END_PROCEDURE
        case ('rank')
            if (rank_depth > 0 .and. (is_op(1, '(') .or. is_word(1, 'default'))) &
                block_end = S_RANK
        case ('rankdefault')
            if (rank_depth > 0) block_end = S_RANK
        case ('endsubmodule'); block_end = S_END_SUBMODULE
        case ('contains'); if (tk(1) == T_EOS) block_end = S_CONTAINS
        case ('enddo'); block_end = S_END_DO
        case ('endif'); block_end = S_END_IF
        case ('elseif'); block_end = S_ELSE_IF
        case ('else')
            if (is_word(1, 'where')) then
                block_end = S_ELSEWHERE
            else if (is_word(1, 'if')) then
                block_end = S_ELSE_IF
            else
                block_end = S_ELSE
            end if
        end select
    end function block_end

    !> A block ended with a statement that closes something other than the
    !> construct being parsed. Report a stray END/ELSE as such; otherwise report
    !> the construct (at line, col) that is missing its END.
    subroutine stray_end(stop_at, construct, line, col)
        integer, value :: stop_at
        character(*), intent(in), optional :: construct
        integer, intent(in), optional :: line, col
        select case (stop_at)
        case (S_END_DO); call error_here('END DO without a matching DO')
        case (S_END_IF); call error_here('END IF without a matching IF')
        case (S_ELSE); call error_here('ELSE without a matching IF')
        case (S_ELSE_IF); call error_here('ELSE IF without a matching IF')
        end select
        if (present(construct)) then
            call die(line, col, 'this '//construct//' has no matching END '//construct, EXIT_SOURCE_ERROR)
        end if
        select case (stop_at)
        case (S_END_FUNCTION); call error_here('END FUNCTION without a matching FUNCTION')
        case (S_END_SUBROUTINE); call error_here('END SUBROUTINE without a matching SUBROUTINE')
        case (S_CASE); call error_here('CASE without a matching SELECT CASE')
        case (S_END_SELECT); call error_here('END SELECT without a matching SELECT CASE')
        case (S_END_TYPE); call error_here('END TYPE without a matching TYPE')
        case (S_ELSEWHERE); call error_here('ELSEWHERE without a matching WHERE')
        case (S_END_WHERE); call error_here('END WHERE without a matching WHERE')
        case (S_END_INTERFACE); call error_here('END INTERFACE without a matching INTERFACE')
        case (S_END_BLOCK); call error_here('END BLOCK without a matching BLOCK')
        case (S_END_CRITICAL); call error_here('END CRITICAL without a matching CRITICAL')
        case (S_END_ASSOCIATE); call error_here('END ASSOCIATE without a matching ASSOCIATE')
        case (S_END_MODULE); call error_here('END MODULE without a matching MODULE')
        case (S_END_PROCEDURE); call error_here('END PROCEDURE without a matching MODULE PROCEDURE')
        case (S_END_SUBMODULE); call error_here('END SUBMODULE without a matching SUBMODULE')
        case (S_CONTAINS)
            call error_here('CONTAINS without a matching program or procedure')
        end select
        call error_here('unexpected END')
    end subroutine stray_end

    !> Parse statements into parent until a block-ending statement; report which.
    recursive subroutine parse_block(parent, stop_at)
        integer, value :: parent
        integer, intent(out) :: stop_at
        integer :: s, lbl
        do
            call skip_eos()
            if (tk(0) == T_EOF) call error_here('unexpected end of file')
            lbl = read_label()
            stop_at = block_end()
            if (stop_at /= S_NONE) then
                block_end_label = 0
                select case (stop_at)
                case (S_END_DO, S_END, S_END_PROGRAM, S_END_FUNCTION, S_END_SUBROUTINE)
                    ! Branching to END DO continues the loop; to END, ends the
                    ! unit (of a module, no statement can branch to it).
                    if (lbl /= 0 .and. nodes(parent)%kind /= N_MODULE) call add_stmt(parent, 0, lbl)
                case (S_END_MODULE, S_END_SUBMODULE, S_CONTAINS, S_END_INTERFACE, S_END_TYPE)
                    ! (Not a branch target.)
                    continue
                case (S_END_IF, S_END_SELECT)
                    block_end_label = lbl
                case default
                    if (lbl /= 0) call error_here('a label on this statement is not supported')
                end select
                return
            end if
            if (lbl /= 0 .and. is_word(0, 'format') .and. is_op(1, '(')) then
                call parse_format_stmt(lbl)
                cycle
            end if
            ! (IMPORT gives no node, and its label no CONTINUE: that would end
            ! the specification part.)
            if (is_word(0, 'import')) lbl = 0
            s = parse_statement()
            call add_stmt(parent, s, lbl)
        end do
    end subroutine parse_block

    !> A statement label at the start of a statement, or 0.
    integer function read_label() result(lbl)
        integer :: ios
        lbl = 0
        if (tk(0) /= T_INT) return
        if (tk(1) == T_EOS) call error_here('a statement label must be followed by a statement')
        call text_int(tx(0), lbl, ios)
        if (ios /= 0 .or. lbl < 1 .or. lbl > 99999 .or. len(tx(0)) > 5) &
            call error_here('a statement label must be 1 to 99999, with at most 5 digits')
        p = p + 1
    end function read_label

    !> Add statement s (0 for a CONTINUE) with label lbl to parent; after an IF
    !> or SELECT CASE construct whose END had a label, add a labeled CONTINUE.
    subroutine add_stmt(parent, s, lbl)
        integer, value :: parent, s, lbl
        integer :: t, c
        t = s
        if (t == 0 .and. lbl /= 0) t = new_node(N_CONTINUE, cur_line(), cur_col())
        if (t == 0) return
        if (lbl /= 0) nodes(t)%label = lbl
        call add_kid(parent, t)
        if ((nodes(t)%kind == N_IF .or. nodes(t)%kind == N_SELECT) .and. block_end_label /= 0) then
            c = new_node(N_CONTINUE, nodes(t)%line, nodes(t)%col)
            nodes(c)%label = block_end_label
            call add_kid(parent, c)
        end if
        block_end_label = 0
    end subroutine add_stmt

    !> The body of DO n ..., up to and including the statement labeled n (or
    !> "n END DO"); loops may share that statement.
    recursive subroutine parse_labeled_body(s, target, line, col)
        integer, value :: s, target, line, col
        integer :: lbl, st, b
        do
            call skip_eos()
            if (tk(0) == T_EOF) call die(line, col, 'no statement has the label '//int_text(target)// &
                                         ' that ends this DO loop', EXIT_SOURCE_ERROR)
            lbl = read_label()
            b = block_end()
            if (b /= S_NONE) then
                if (b == S_END_DO .and. lbl == target) then
                    call add_stmt(s, 0, lbl)
                    call note_do_end(kid(s, nkids(s)))
                    if (is_word(0, 'enddo')) then
                        p = p + 1
                    else
                        p = p + 2
                    end if
                    call expect_eos()
                    return
                end if
                call die(line, col, 'no statement has the label '//int_text(target)//' that ends this DO loop', &
                         EXIT_SOURCE_ERROR)
            end if
            shared_end = 0
            if (lbl /= 0 .and. is_word(0, 'format') .and. is_op(1, '(')) then
                if (lbl == target) call error_here('a FORMAT statement cannot end a DO loop')
                call parse_format_stmt(lbl)
                cycle
            end if
            st = parse_statement()
            call add_stmt(s, st, lbl)
            if (lbl == target) call note_do_end(st)
            if (lbl == target .or. shared_end == target) then
                shared_end = target
                return
            end if
        end do
    end subroutine parse_labeled_body

    !> FORMAT (...) with label lbl, the current token being FORMAT. Its text is
    !> rebuilt from the tokens: blanks outside strings do not matter in a
    !> format, and the tokens keep the characters of names and numbers.
    subroutine parse_format_stmt(lbl)
        integer, value :: lbl
        character(:), allocatable :: text, next_name
        integer :: line, col
        line = cur_line()
        col = cur_col()
        p = p + 1
        if (.not. is_op(0, '(')) call error_here('expected "(" after FORMAT'//found())
        text = ''
        do while (tk(0) /= T_EOS .and. tk(0) /= T_EOF)
            if (tk(0) == T_STR) then
                text = text//quoted(tx(0))
            else
                if (tk(0) == T_INT .and. tk(1) == T_NAME) then
                    next_name = tx(1)
                    if (next_name(1:1) == 'h') call error_here('Hollerith constants (nH...) in a FORMAT are '// &
                                                           'supported only in fixed form; use a quoted string')
                end if
                text = text//tx(0)
            end if
            p = p + 1
        end do
        if (text(len(text):len(text)) /= ')') call die(line, col, 'a FORMAT statement must end with ")"', &
                                                        EXIT_SOURCE_ERROR)
        call expect_eos()
        call add_format(fmt_defs, nfmt_defs, lbl, 0, text, line, col)
    contains
        function quoted(s) result(q)
            character(*), intent(in) :: s
            character(:), allocatable :: q
            integer :: i
            q = "'"
            do i = 1, len(s)
                if (s(i:i) == "'") then
                    q = q//"''"
                else
                    q = q//s(i:i)
                end if
            end do
            q = q//"'"
        end function quoted
    end subroutine parse_format_stmt

    subroutine add_format(list, n, lbl, node, text, line, col)
        type(format_t), allocatable, intent(inout) :: list(:)
        integer, intent(inout) :: n
        integer, value :: lbl, node
        character(*), intent(in) :: text
        integer, intent(in), optional :: line, col
        type(format_t), allocatable :: tmp(:)
        if (.not. allocated(list)) allocate (list(16))
        if (n == size(list)) then
            allocate (tmp(2*n))
            tmp(1:n) = list(1:n)
            call move_alloc(tmp, list)
        end if
        n = n + 1
        list(n)%label = lbl
        list(n)%node = node
        list(n)%text = text
        if (present(line)) then
            list(n)%line = line
            list(n)%col = col
        else
            list(n)%line = cur_line()
            list(n)%col = cur_col()
        end if
    end subroutine add_format

    !> At the end of a program unit whose FORMAT statements and references
    !> start after d0 and r0: give each reference its format.
    subroutine resolve_formats(d0, r0)
        integer, value :: d0, r0
        integer :: i, j, k
        logical :: found
        do i = d0 + 1, nfmt_defs
            do j = d0 + 1, i - 1
                if (fmt_defs(j)%label == fmt_defs(i)%label) &
                    call die(fmt_defs(i)%line, fmt_defs(i)%col, 'the label '//int_text(fmt_defs(i)%label)// &
                             ' is on another FORMAT statement too', EXIT_SOURCE_ERROR)
            end do
        end do
        ! (For -Wunused-label: the FORMAT statements nothing refers to.)
        do i = d0 + 1, nfmt_defs
            found = .false.
            do j = r0 + 1, nfmt_refs
                if (fmt_refs(j)%label == fmt_defs(i)%label) found = .true.
            end do
            if (.not. found) call note_unused_format(fmt_defs(i)%label, fmt_defs(i)%line, fmt_defs(i)%col)
        end do
        do i = r0 + 1, nfmt_refs
            found = .false.
            do j = d0 + 1, nfmt_defs
                if (fmt_defs(j)%label /= fmt_refs(i)%label) cycle
                k = fmt_refs(i)%node
                nodes(k)%name = fmt_defs(j)%text
                found = .true.
                exit
            end do
            if (.not. found) call die(fmt_refs(i)%line, fmt_refs(i)%col, 'no FORMAT statement has the label '// &
                                      int_text(fmt_refs(i)%label), EXIT_SOURCE_ERROR)
        end do
        nfmt_defs = d0
        nfmt_refs = r0
    end subroutine resolve_formats

    subroutine text_int(text, v, ios)
        character(*), intent(in) :: text
        integer, intent(out) :: v, ios
        read (text, *, iostat=ios) v
    end subroutine text_int

    function int_text(v) result(t)
        integer, value :: v
        character(:), allocatable :: t
        character(12) :: buf
        write (buf, '(i0)') v
        t = trim(buf)
    end function int_text

    ! ---------------------------------------------------------------- statements
    !> One statement, after any label: an optional construct name, then by its
    !> first keyword the parse procedure of its kind; a line that starts with a
    !> name followed by =, ( or % is an assignment. Returns the statement's node.
    recursive integer function parse_statement() result(s)
        character(:), allocatable :: cname, kw
        integer :: line, col, j
        line = cur_line()
        col = cur_col()
        if (tk(0) == T_INT) call error_here('a statement label is not allowed here')
        cname = ''
        if (tk(0) == T_NAME .and. is_op(1, ':') .and. tk(2) == T_NAME) then
            cname = tx(0)
            p = p + 2
            if (.not. (is_word(0, 'do') .or. is_word(0, 'select') .or. is_word(0, 'selectcase') .or. &
                       is_word(0, 'block') .or. is_word(0, 'associate') .or. is_word(0, 'selecttype') .or. &
                       is_word(0, 'if') .or. is_word(0, 'forall') .or. is_word(0, 'selectrank') .or. &
                       is_word(0, 'critical'))) &
                call error_here('a construct name must be on IF, DO, SELECT CASE, SELECT TYPE, SELECT RANK, '// &
                                'BLOCK, ASSOCIATE, CRITICAL or FORALL'//found())
        end if
        if (tk(0) /= T_NAME) call error_here('expected a statement'//found())
        if (is_op(1, '=') .or. is_op(1, '=>')) then
            s = parse_assignment()
            return
        end if
        if (is_op(1, '(') .or. is_op(1, '%') .or. is_op(1, '[')) then
            ! name(...) =, name(...)(i:j) =, name%comp(...)%comp = ...,
            ! and coindexed: name[i] = ...
            j = 1
            do
                if (is_op(j, '(')) then
                    j = after_parens(j)
                else if (is_op(j, '[')) then
                    j = after_brackets(j)
                else if (is_op(j, '%') .and. tk(j + 1) == T_NAME) then
                    j = j + 2
                else
                    exit
                end if
            end do
            if (is_op(j, '=') .or. is_op(j, '=>')) then
                s = parse_assignment()
                return
            end if
        end if
        kw = tx(0)
        if (std_level > 0) call std_statement(kw)
        select case (kw)
        case ('implicit')
            p = p + 1
            if (.not. is_word(0, 'none')) then
                s = parse_implicit(line, col)
                return
            end if
            p = p + 1
            s = new_node(N_IMPLICIT_NONE, line, col)
            ! ival: IMPLICIT_NONE_TYPE and IMPLICIT_NONE_EXTERNAL bits. Without a
            ! list, or with an empty one, it is IMPLICIT NONE (TYPE).
            nodes(s)%ival = IMPLICIT_NONE_TYPE
            if (is_op(0, '(')) then
                call std_require(2018, 'IMPLICIT NONE with a list', cur_line(), cur_col())
                p = p + 1
                if (.not. is_op(0, ')')) then
                    nodes(s)%ival = 0
                    do
                        if (is_word(0, 'type')) then
                            nodes(s)%ival = ior(nodes(s)%ival, int(IMPLICIT_NONE_TYPE, kind=i8))
                        else if (is_word(0, 'external')) then
                            nodes(s)%ival = ior(nodes(s)%ival, int(IMPLICIT_NONE_EXTERNAL, kind=i8))
                        else
                            call error_here('expected TYPE or EXTERNAL in IMPLICIT NONE (...)'//found())
                        end if
                        p = p + 1
                        if (.not. is_op(0, ',')) exit
                        p = p + 1
                    end do
                end if
                call expect_op(')')
            end if
            call expect_eos()
        case ('integer', 'real', 'logical', 'double', 'doubleprecision', 'character', 'complex', 'doublecomplex')
            s = parse_declaration()
        case ('type')
            if (is_op(1, '(')) then
                s = parse_declaration()
            else
                s = parse_type_def()
            end if
        case ('class')
            if (.not. is_op(1, '(')) call error_here('expected ( after CLASS')
            s = parse_declaration()
        case ('typeof', 'classof')
            ! TYPEOF(x) and CLASSOF(x) declarations (F2023).
            if (.not. is_op(1, '(')) call error_here('expected ( after TYPEOF or CLASSOF')
            s = parse_declaration()
        case ('procedure')
            ! PROCEDURE(interface) [, attributes] :: names
            if (.not. is_op(1, '(')) call error_here('expected ( after PROCEDURE')
            s = parse_declaration()
        case ('if')
            s = parse_if(cname)
        case ('do')
            s = parse_do(cname)
        case ('select', 'selectcase', 'selecttype', 'selectrank')
            if (kw == 'selecttype') then
                s = parse_select_type(cname, line, col)
            else if (kw == 'selectrank') then
                s = parse_select_rank(cname, line, col)
            else
                s = parse_select(cname)
            end if
        case ('where')
            s = parse_where()
        case ('exit', 'cycle')
            p = p + 1
            if (kw == 'exit') then
                s = new_node(N_EXIT, line, col)
            else
                s = new_node(N_CYCLE, line, col)
            end if
            if (tk(0) == T_NAME) then
                nodes(s)%name = tx(0)
                p = p + 1
            end if
            call expect_eos()
        case ('print')
            s = parse_print()
        case ('write')
            s = parse_write()
        case ('stop')
            p = p + 1
            s = parse_stop(line, col, .false.)
        case ('error')
            p = p + 1
            if (.not. is_word(0, 'stop')) call error_here('expected STOP after ERROR')
            p = p + 1
            s = parse_stop(line, col, .true.)
        case ('errorstop')
            p = p + 1
            s = parse_stop(line, col, .true.)
        case ('pause')
            ! PAUSE [code] (deleted in F95): N_STOP with ival 2.
            call std_deleted(1995, 'PAUSE', line, col)
            p = p + 1
            s = parse_stop(line, col, .false.)
            if (nodes(s)%b /= 0) call error_at_node(s, 'PAUSE has no QUIET=')
            nodes(s)%ival = 2
        case ('continue')
            p = p + 1
            call expect_eos()
            s = new_node(N_CONTINUE, line, col)
        case ('call')
            s = parse_call()
        case ('use')
            s = parse_use()
        case ('private', 'public')
            p = p + 1
            s = new_node(N_ACCESS, line, col)
            if (kw == 'private') nodes(s)%ival = 1
            if (is_op(0, '::')) then
                p = p + 1
                if (tk(0) == T_EOS) call error_here('expected a list of names after "::"')
            end if
            if (tk(0) /= T_EOS) call parse_name_list(s)
            call expect_eos()
        case ('return')
            p = p + 1
            if (tk(0) /= T_EOS) call error_here('alternate returns are not supported')
            call expect_eos()
            s = new_node(N_RETURN, line, col)
        case ('allocate', 'deallocate')
            p = p + 1
            if (kw == 'allocate') then
                s = new_node(N_ALLOCATE, line, col)
            else
                s = new_node(N_DEALLOCATE, line, col)
            end if
            call expect_op('(')
            nodes(s)%name = ''
            ! A type-spec: intrinsic (op = BASE_ type, a = kind, b = length) or derived (name).
            if (kw == 'allocate') then
                if (.not. parse_type_spec(s, 'ALLOCATE')) then
                    if (tk(0) == T_NAME .and. is_op(1, '::')) then
                        nodes(s)%name = tx(0)
                        p = p + 2
                    end if
                end if
            end if
            call parse_args(s)
            ! (-std: SOURCE= F2003, MOLD= F2008, and a type-spec F2003.)
            if (std_level > 0) then
                if (nodes(s)%name /= '' .or. nodes(s)%op /= 0) &
                    call std_require(2003, 'a type in ALLOCATE', line, col)
                block
                    integer :: q
                    do q = 1, nkids(s)
                        if (nodes(kid(s, q))%kind /= N_KWARG) cycle
                        select case (nodes(kid(s, q))%name)
                        case ('source', 'errmsg')
                            call std_require(2003, upper_kw(nodes(kid(s, q))%name)//'= in '//upper_kw(kw), line, col)
                        case ('mold')
                            call std_require(2008, 'MOLD= in ALLOCATE', line, col)
                        end select
                    end do
                end block
            end if
            call expect_eos()
        case ('module')
            call error_here('a module cannot be inside a program or procedure')
        case ('function', 'subroutine', 'pure', 'simple', 'elemental', 'recursive', 'impure')
            call error_here('a procedure in a program must come after CONTAINS')
        case ('read')
            s = parse_read()
        case ('open', 'close', 'inquire', 'rewind', 'backspace', 'endfile', 'flush')
            s = parse_io_control(kw)
        case ('dimension', 'allocatable', 'parameter', 'save', 'intrinsic', 'target', 'optional', 'intent', &
              'external', 'pointer', 'value', 'volatile', 'contiguous')
            s = parse_attr_stmt(kw)
        case ('data')
            s = parse_data()
        case ('interface')
            s = parse_interface()
        case ('abstract')
            if (.not. is_word(1, 'interface')) call error_here('expected INTERFACE after ABSTRACT')
            p = p + 1
            s = parse_interface()
            nodes(s)%op = 1
        case ('goto', 'go')
            s = parse_goto()
        case ('import')
            ! In an interface body: the host's entities are visible anyway.
            do while (tk(0) /= T_EOS)
                p = p + 1
            end do
            call expect_eos()
            s = 0
        case ('nullify')
            p = p + 1
            s = new_node(N_NULLIFY, line, col)
            call expect_op('(')
            call parse_args(s)
            call expect_eos()
        case ('block')
            if (tk(1) /= T_EOS) call error_here('expected the end of the statement after BLOCK')
            s = parse_block_construct(cname)
        case ('associate')
            s = parse_associate(cname)
        case ('assign')
            s = parse_assign_label()
        case ('namelist')
            s = parse_namelist()
        case ('critical')
            s = parse_critical(cname)
        case ('sync', 'syncall', 'syncimages', 'syncmemory')
            s = parse_sync()
        case ('lock', 'unlock')
            s = parse_lock()
        case ('event')
            s = parse_event()
        case ('form', 'change', 'syncteam', 'endteam', 'formteam', 'changeteam')
            call error_here('teams (FORM TEAM, CHANGE TEAM) are not supported yet')
        case ('fail', 'failimage')
            call error_here('FAIL IMAGE is not supported yet')
        case ('equivalence')
            s = parse_equivalence()
        case ('common')
            s = parse_common()
        case ('contains', &
              'entry')
            call error_here(upper_kw(kw)//' statements are not supported yet')
        case ('forall')
            s = parse_forall(cname)
        case ('format')
            call error_here('a FORMAT statement needs a statement label, as in 10 format (i5)')
        case ('include')
            call error_here("an INCLUDE line has the form INCLUDE 'file', alone on its line")
        case ('enum')
            s = parse_enum()
        case ('enumeration')
            if (.not. is_word(1, 'type')) call error_here('expected ENUMERATION TYPE')
            s = parse_enum_type()
        case ('enumerator')
            call error_here('an ENUMERATOR statement must be inside ENUM, BIND(C) ... END ENUM')
        case default
            call error_here('unrecognized statement "'//kw//'"')
        end select
    end function parse_statement

    function upper_kw(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: i, c
        r = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('a') .and. c <= iachar('z')) r(i:i) = achar(c - 32)
        end do
    end function upper_kw

    !> A name, or a generic spec OPERATOR(op) or ASSIGNMENT(=), as one name.
    function generic_name() result(nm)
        character(:), allocatable :: nm
        if ((is_word(0, 'operator') .or. is_word(0, 'assignment')) .and. is_op(1, '(')) then
            nm = tx(0)//'('
            p = p + 2
            if (tk(0) /= T_OP) call error_here('expected an operator'//found())
            if (nm == 'assignment(' .and. tx(0) /= '=') call error_here('expected = in ASSIGNMENT(=)')
            if (nm == 'operator(' .and. tx(0) == '=') call error_here('use ASSIGNMENT(=) for assignment')
            nm = nm//tx(0)//')'
            p = p + 1
            call expect_op(')')
        else
            nm = expect_name('a name')
        end if
    end function generic_name

    subroutine parse_name_list(s)
        integer, value :: s
        integer :: item
        do
            item = new_node(N_NAME, cur_line(), cur_col())
            call set_name(item, generic_name())
            call add_kid(s, item)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
    end subroutine parse_name_list

    !> USE [, INTRINSIC] [::] name [, ONLY: list | , rename-list]
    integer function parse_use() result(s)
        integer :: item, remote
        s = new_node(N_USE, cur_line(), cur_col())
        p = p + 1
        if (is_op(0, ',')) then
            p = p + 1
            if (is_word(0, 'intrinsic')) then
                nodes(s)%op = 1
            else if (.not. is_word(0, 'non_intrinsic')) then
                call error_here('expected INTRINSIC or NON_INTRINSIC'//found())
            end if
            p = p + 1
            call expect_op('::')
        else if (is_op(0, '::')) then
            p = p + 1
        end if
        nodes(s)%name = expect_name('a module name')
        if (is_op(0, ',')) then
            p = p + 1
            if (is_word(0, 'only') .and. is_op(1, ':')) then
                p = p + 2
                nodes(s)%ival = 1
                if (tk(0) == T_EOS) then
                    p = p + 1
                    return
                end if
            end if
            do
                item = new_node(N_NAME, cur_line(), cur_col())
                call set_name(item, generic_name())
                if (is_op(0, '=>')) then
                    p = p + 1
                    remote = new_node(N_NAME, cur_line(), cur_col())
                    call set_name(remote, generic_name())
                    nodes(item)%a = remote
                else if (nodes(s)%ival == 0) then
                    call error_here('expected "=>" in the rename list of USE')
                end if
                call add_kid(s, item)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
        end if
        call expect_eos()
    end function parse_use

    integer function parse_call() result(s)
        integer :: line, col, d
        line = cur_line()
        col = cur_col()
        p = p + 1
        if (tk(0) /= T_NAME) call error_here('expected a subroutine name after CALL'//found())
        s = new_node(N_CALL_STMT, line, col)
        nodes(s)%name = tx(0)
        if (is_op(1, '%') .or. (is_op(1, '(') .and. is_op(after_parens(1), '%'))) then
            ! CALL obj%binding(args): a type-bound procedure.
            d = parse_primary()
            if (nodes(d)%kind /= N_COMPONENT) call error_here('expected a type-bound procedure after CALL')
            nodes(s)%a = d
            nodes(s)%name = nodes(d)%name
            call expect_eos()
            return
        end if
        p = p + 1
        if (is_op(0, '(')) then
            p = p + 1
            call parse_args(s)
        end if
        call expect_eos()
    end function parse_call

    !> Offset from p of the token after the parenthesized list that starts at
    !> offset k.
    integer function after_brackets(k) result(j)
        integer, value :: k
        integer :: level
        level = 0
        j = k
        do
            if (tk(j) == T_EOS .or. tk(j) == T_EOF) return
            if (is_op(j, '[')) level = level + 1
            if (is_op(j, ']')) then
                level = level - 1
                if (level == 0) then
                    j = j + 1
                    return
                end if
            end if
            j = j + 1
        end do
    end function after_brackets

    integer function after_parens(k) result(j)
        integer, value :: k
        integer :: level
        level = 0
        j = k
        do
            if (tk(j) == T_EOS .or. tk(j) == T_EOF) return
            if (is_op(j, '(')) level = level + 1
            if (is_op(j, ')')) then
                level = level - 1
                if (level == 0) then
                    j = j + 1
                    return
                end if
            end if
            j = j + 1
        end do
    end function after_parens

    !> Arguments or subscripts after "(", through the closing ")". Each is an
    !> expression, a keyword argument (N_KWARG) or a subscript triplet (N_RANGE).
    recursive subroutine parse_args(parent)
        integer, value :: parent
        integer :: arg, val
        if (is_op(0, ')')) then
            p = p + 1
            return
        end if
        do
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                arg = new_node(N_KWARG, cur_line(), cur_col())
                nodes(arg)%name = tx(0)
                p = p + 2
                val = parse_expr()
                nodes(arg)%a = val
            else
                arg = parse_subscript()
            end if
            call add_kid(parent, arg)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    end subroutine parse_args

    !> An expression, or a triplet [lo] : [hi] [: stride].
    recursive integer function parse_subscript() result(e)
        integer :: lo, hi, st, l, c
        l = cur_line(); c = cur_col()
        if (is_op(0, '@')) then
            ! A multiple subscript (F2023): @v, or @lo:hi:stride.
            call std_require(2023, 'a multiple subscript, @v,', l, c)
            p = p + 1
            lo = parse_subscript()
            e = new_node(N_MULTI, l, c)
            nodes(e)%a = lo
            return
        end if
        lo = 0
        if (.not. is_op(0, ':') .and. .not. is_op(0, '::')) then
            lo = parse_expr()
            if (.not. is_op(0, ':') .and. .not. is_op(0, '::')) then
                e = lo
                return
            end if
        end if
        hi = 0
        st = 0
        if (is_op(0, '::')) then
            p = p + 1
            st = parse_expr()
        else
            p = p + 1
            if (.not. (is_op(0, ',') .or. is_op(0, ')') .or. is_op(0, ':'))) hi = parse_expr()
            if (is_op(0, ':')) then
                p = p + 1
                st = parse_expr()
            end if
        end if
        e = new_node(N_RANGE, l, c)
        nodes(e)%a = lo
        nodes(e)%b = hi
        nodes(e)%c = st
    end function parse_subscript

    !> Array bounds in a declaration: (spec, ...) where spec is hi, lo:hi, ":",
    !> "*" or lo:*.
    integer function parse_shape() result(sh)
        integer :: spec, lo, hi, l, c
        sh = new_node(N_SHAPE, cur_line(), cur_col())
        call expect_op('(')
        if (is_op(0, '..')) then
            call std_require(2018, 'assumed rank, x(..),', cur_line(), cur_col())
            ! Assumed rank, x(..): no dimensions, ival = 1.
            p = p + 1
            call expect_op(')')
            nodes(sh)%ival = 1
            return
        end if
        do
            l = cur_line(); c = cur_col()
            if (is_op(0, ':')) then
                p = p + 1
                spec = new_node(N_RANGE, l, c)
            else if (is_op(0, '*')) then
                p = p + 1
                spec = new_node(N_RANGE, l, c)
                nodes(spec)%ival = 1
            else
                lo = parse_expr()
                if (is_op(0, ':')) then
                    p = p + 1
                    if (is_op(0, '*')) then
                        p = p + 1
                        spec = new_node(N_RANGE, l, c)
                        nodes(spec)%a = lo
                        nodes(spec)%ival = 1
                    else
                        if (is_op(0, ',') .or. is_op(0, ')')) then
                            ! Assumed shape with a lower bound, for a dummy argument.
                            spec = new_node(N_RANGE, l, c)
                            nodes(spec)%a = lo
                            call add_kid(sh, spec)
                            if (.not. is_op(0, ',')) exit
                            p = p + 1
                            cycle
                        end if
                        hi = parse_expr()
                        spec = new_node(N_RANGE, l, c)
                        nodes(spec)%a = lo
                        nodes(spec)%b = hi
                    end if
                else
                    spec = lo
                end if
            end if
            call add_kid(sh, spec)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    end function parse_shape

    integer function parse_assignment() result(s)
        integer :: target, value, line, col
        line = cur_line()
        col = cur_col()
        if (is_op(1, '(') .or. is_op(1, '%') .or. is_op(1, '[')) then
            target = parse_primary()
        else
            target = new_node(N_NAME, line, col)
            nodes(target)%name = tx(0)
            p = p + 1
        end if
        if (is_op(0, '=>')) then
            ! Pointer assignment.
            p = p + 1
            value = parse_expr()
            call expect_eos()
            s = new_node(N_PTR_ASSIGN, line, col)
            nodes(s)%a = target
            nodes(s)%b = value
            return
        end if
        call expect_op('=')
        value = parse_expr()
        call expect_eos()
        s = new_node(N_ASSIGN, line, col)
        nodes(s)%a = target
        nodes(s)%b = value
    end function parse_assignment

    !> [name:] BLOCK, specification part, executable statements, END BLOCK [name].
    recursive integer function parse_block_construct(cname) result(s)
        character(*), intent(in) :: cname
        integer :: line, col, stop_at
        line = cur_line()
        col = cur_col()
        s = new_node(N_BLOCK, line, col)
        nodes(s)%name = cname
        p = p + 1
        call expect_eos()
        call parse_block(s, stop_at)
        if (stop_at /= S_END_BLOCK) then
            if (stop_at == S_END_PROGRAM .or. stop_at == S_END) call stray_end(stop_at, 'BLOCK', line, col)
            call stray_end(stop_at)
        end if
        call end_construct('BLOCK', cname)
        call normalize_spec(s, 0)
    end function parse_block_construct

    !> [name:] ASSOCIATE (a => selector, ...), statements, END ASSOCIATE [name].
    recursive integer function parse_associate(cname) result(s)
        character(*), intent(in) :: cname
        integer :: line, col, stop_at, list, k, e
        line = cur_line()
        col = cur_col()
        s = new_node(N_ASSOCIATE, line, col)
        nodes(s)%name = cname
        p = p + 1
        call expect_op('(')
        list = new_node(N_ARGLIST, cur_line(), cur_col())
        nodes(s)%a = list
        do
            k = new_node(N_KWARG, cur_line(), cur_col())
            nodes(k)%name = expect_name('an associate name')
            call expect_op('=>')
            e = parse_expr()
            nodes(k)%a = e
            call add_kid(list, k)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
        call expect_eos()
        call parse_block(s, stop_at)
        if (stop_at /= S_END_ASSOCIATE) then
            if (stop_at == S_END_PROGRAM .or. stop_at == S_END) call stray_end(stop_at, 'ASSOCIATE', line, col)
            call stray_end(stop_at)
        end if
        call end_construct('ASSOCIATE', cname)
    end function parse_associate

    !> END word [name] (or ENDword [name]) closing a construct named cname.
    subroutine end_construct(word, cname)
        character(*), intent(in) :: word, cname
        if (tk(0) == T_NAME .and. tx(0) == 'end') then
            p = p + 2
        else
            p = p + 1
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= cname) call error_here('END '//word//' name "'//tx(0)//'" does not match the construct')
            p = p + 1
        else if (cname /= '') then
            call error_here('END '//word//' for construct "'//cname//'" requires its name')
        end if
        call expect_eos()
    end subroutine end_construct

    !> GO TO label, or GO TO (l1, l2, ...) [,] expr.
    integer function parse_goto() result(s)
        integer :: e, l
        s = new_node(N_GOTO, cur_line(), cur_col())
        if (is_word(0, 'go')) then
            p = p + 1
            if (.not. is_word(0, 'to')) call error_here('expected TO after GO')
        end if
        p = p + 1
        if (tk(0) == T_INT) then
            nodes(s)%ival = label_value()
        else if (is_op(0, '(')) then
            nodes(s)%op = 1
            p = p + 1
            do
                l = new_node(N_INT, cur_line(), cur_col())
                nodes(l)%ival = label_value()
                call add_kid(s, l)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
            if (is_op(0, ',')) p = p + 1
            e = parse_expr()
            nodes(s)%a = e
        else if (tk(0) == T_NAME) then
            s = assigned_goto(s)
            return
        else
            call error_here('expected a label after GO TO'//found())
        end if
        call expect_eos()
    end function parse_goto

    !> ASSIGN label TO v (deleted in F95): v = label, an INTEGER assignment.
    !> The assigned GO TO that uses v, assigned_goto, compares it with labels.
    integer function parse_assign_label() result(s)
        integer :: line, col, lbl, t, v
        character(len=12) :: buf
        line = cur_line()
        col = cur_col()
        call std_deleted(1995, 'the ASSIGN statement', line, col)
        p = p + 1
        lbl = label_value()
        if (.not. is_word(0, 'to')) call error_here('expected TO after the label of ASSIGN'//found())
        p = p + 1
        if (tk(0) /= T_NAME) call error_here('expected an INTEGER variable after ASSIGN ... TO'//found())
        t = new_node(N_NAME, cur_line(), cur_col())
        nodes(t)%name = tx(0)
        p = p + 1
        call expect_eos()
        v = new_node(N_INT, line, col)
        write (buf, '(i0)') lbl
        nodes(v)%name = trim(buf)
        s = new_node(N_ASSIGN, line, col)
        nodes(s)%a = t
        nodes(s)%b = v
    end function parse_assign_label

    !> The assigned GO TO v [[,] (l1, l2, ...)] (deleted in F95), at v, g
    !> being the N_GOTO made for it: SELECT CASE (v) with a CASE (li) GO TO
    !> li for each label of the list, which it needs.
    integer function assigned_goto(g) result(s)
        integer, value :: g
        integer :: line, col, c, items, lbl, k, v
        character(len=12) :: buf
        line = nodes(g)%line
        col = nodes(g)%col
        call std_deleted(1995, 'the assigned GO TO', line, col)
        v = new_node(N_NAME, cur_line(), cur_col())
        nodes(v)%name = tx(0)
        p = p + 1
        if (is_op(0, ',')) p = p + 1
        if (.not. is_op(0, '(')) call error_here('an assigned GO TO without a list of labels is not '// &
                                                 'supported; give them, as in GO TO '//nodes(v)%name//', (10, 20)')
        p = p + 1
        s = new_node(N_SELECT, line, col)
        nodes(s)%name = ''
        nodes(s)%a = v
        do
            lbl = label_value()
            write (buf, '(i0)') lbl
            c = new_node(N_CASE, line, col)
            items = new_node(N_ARGLIST, line, col)
            call set_a(c, items)
            k = new_node(N_INT, line, col)
            nodes(k)%name = trim(buf)
            call add_kid(items, k)
            k = new_node(N_GOTO, line, col)
            nodes(k)%ival = lbl
            call add_kid(c, k)
            call add_kid(s, c)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
        call expect_eos()
    end function assigned_goto

    !> END=, ERR= or EOR= label of a READ or WRITE statement s.
    subroutine add_branch(s)
        integer, value :: s
        integer :: k, b
        if (nodes(s)%branches == 0) then
            b = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(s)%branches = b
        end if
        k = new_node(N_KWARG, cur_line(), cur_col())
        nodes(k)%name = tx(0)
        p = p + 2
        nodes(k)%ival = label_value()
        do b = 1, nkids(nodes(s)%branches)
            if (nodes(kid(nodes(s)%branches, b))%name == nodes(k)%name) &
                call error_here(upper_kw(nodes(k)%name)//'= is given twice')
        end do
        call add_kid(nodes(s)%branches, k)
    end subroutine add_branch

    !> A label in a GO TO, arithmetic IF or END=, ERR=, EOR= specifier.
    integer function label_value() result(lbl)
        integer :: ios
        if (tk(0) /= T_INT) call error_here('expected a statement label'//found())
        call text_int(tx(0), lbl, ios)
        if (ios /= 0 .or. lbl < 1 .or. lbl > 99999) call error_here('a statement label must be 1 to 99999')
        p = p + 1
    end function label_value

    !> INTERFACE, interface bodies (functions and subroutines with only their
    !> specification part), END INTERFACE. Generic interfaces are not supported.
    recursive integer function parse_interface() result(s)
        integer :: f
        s = new_node(N_INTERFACE, cur_line(), cur_col())
        p = p + 1
        nodes(s)%name = ''
        if (tk(0) /= T_EOS) call set_name(s, generic_name())
        call expect_eos()
        do
            call skip_eos()
            if (tk(0) == T_EOF) call error_here('unexpected end of file: missing END INTERFACE')
            ! (A label on a statement here: not a branch target.)
            if (tk(0) == T_INT) f = read_label()
            if (block_end() == S_END_INTERFACE) exit
            if ((is_word(0, 'module') .and. is_word(1, 'procedure')) .or. is_word(0, 'procedure')) then
                if (nodes(s)%name == '') call error_here('MODULE PROCEDURE needs a generic interface, '// &
                                                         'as in INTERFACE name')
                if (is_word(0, 'module')) p = p + 1
                p = p + 1
                if (is_op(0, '::')) p = p + 1
                call parse_name_list(s)
                call expect_eos()
                cycle
            end if
            if (.not. starts_procedure()) call error_here('expected a FUNCTION or SUBROUTINE interface body'//found())
            f = parse_function()
            call add_kid(s, f)
        end do
        if (is_word(0, 'endinterface')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) /= T_EOS) then
            if (generic_name() /= nodes(s)%name) call error_here('END INTERFACE does not name this interface')
        end if
        call expect_eos()
    end function parse_interface

    !> ENUM, BIND(C) ... END ENUM (F2003): its enumerators are named INTEGER
    !> constants of kind C_INT (4), as one declaration. An enumerator without a
    !> value is the previous one plus 1, or 0 when it is the first.
    integer function parse_enum() result(s)
        integer :: e, init, prev, one, line, col
        logical :: has_colons
        line = cur_line()
        col = cur_col()
        p = p + 1
        if (.not. (is_op(0, ',') .and. is_word(1, 'bind') .and. is_op(2, '('))) &
            call error_here('an ENUM needs BIND(C), as in ENUM, BIND(C)')
        p = p + 3
        if (.not. is_word(0, 'c')) call error_here('expected BIND(C)'//found())
        p = p + 1
        call expect_op(')')
        call expect_eos()
        s = new_node(N_DECL, line, col)
        nodes(s)%op = BASE_INTEGER
        nodes(s)%ival = DECL_PARAMETER
        prev = 0
        do
            call skip_eos()
            if (tk(0) == T_EOF) call error_here('unexpected end of file: missing END ENUM')
            if (is_word(0, 'endenum') .or. (is_word(0, 'end') .and. is_word(1, 'enum'))) exit
            if (is_word(0, 'end') .or. block_end() /= S_NONE) call error_here('missing END ENUM')
            if (.not. is_word(0, 'enumerator')) &
                call error_here('only ENUMERATOR statements can be inside an ENUM'//found())
            p = p + 1
            has_colons = is_op(0, '::')
            if (has_colons) p = p + 1
            do
                if (tk(0) /= T_NAME) call error_here('expected an enumerator name'//found())
                e = new_node(N_ENTITY, cur_line(), cur_col())
                nodes(e)%name = tx(0)
                p = p + 1
                if (is_op(0, '(')) call error_here('an enumerator cannot be an array')
                if (is_op(0, '=')) then
                    if (.not. has_colons) call error_here('an enumerator with a value requires "::", '// &
                                                          'as in ENUMERATOR :: name = value')
                    p = p + 1
                    init = parse_expr()
                else if (prev == 0) then
                    init = new_node(N_INT, nodes(e)%line, nodes(e)%col)
                    nodes(init)%name = '0'
                else
                    init = new_node(N_BINARY, nodes(e)%line, nodes(e)%col)
                    nodes(init)%op = OP_ADD
                    call set_a(init, new_node(N_NAME, nodes(e)%line, nodes(e)%col))
                    nodes(nodes(init)%a)%name = nodes(prev)%name
                    one = new_node(N_INT, nodes(e)%line, nodes(e)%col)
                    nodes(one)%name = '1'
                    nodes(init)%b = one
                end if
                nodes(e)%a = init
                nodes(e)%ival = 2
                call add_kid(s, e)
                prev = e
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_eos()
        end do
        if (nkids(s) == 0) call error_here('an ENUM must have at least one ENUMERATOR')
        if (is_word(0, 'endenum')) then
            p = p + 1
        else
            p = p + 2
        end if
        call expect_eos()
    end function parse_enum

    !> COMMON [/name/] objects [[,] /name/ objects] ...: N_COMMON, a kid
    !> (N_ARGLIST, name = the block's name, '' for blank common) for each block.
    integer function parse_common() result(s)
        integer :: g, e
        s = new_node(N_COMMON, cur_line(), cur_col())
        p = p + 1
        do
            g = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(g)%name = ''
            if (is_op(0, '//')) then
                p = p + 1
            else if (is_op(0, '/')) then
                p = p + 1
                if (.not. is_op(0, '/')) then
                    if (tk(0) /= T_NAME) call error_here('expected a COMMON block name'//found())
                    nodes(g)%name = tx(0)
                    p = p + 1
                end if
                call expect_op('/')
            end if
            do
                if (tk(0) /= T_NAME) call error_here('expected a variable in the COMMON statement'//found())
                ! (A name, with b its shape when given here, which
                ! normalize_spec moves to its declaration.)
                e = new_node(N_NAME, cur_line(), cur_col())
                nodes(e)%name = tx(0)
                p = p + 1
                if (is_op(0, '(')) call set_b(e, parse_shape())
                call add_kid(g, e)
                if (.not. is_op(0, ',')) exit
                p = p + 1
                if (is_op(0, '/')) exit
            end do
            call add_kid(s, g)
            if (.not. is_op(0, '/') .and. .not. is_op(0, '//')) exit
        end do
        call expect_eos()
    end function parse_common

    !> EQUIVALENCE (a, b [, ...]) [, (...)] ...: N_EQUIV, a kid (N_ARGLIST) for
    !> each group of objects.
    integer function parse_equivalence() result(s)
        integer :: g, e
        s = new_node(N_EQUIV, cur_line(), cur_col())
        p = p + 1
        do
            g = new_node(N_ARGLIST, cur_line(), cur_col())
            call expect_op('(')
            do
                e = parse_primary()
                call add_kid(g, e)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
            if (nkids(g) < 2) call error_at_node(g, 'an EQUIVALENCE group needs at least two objects')
            call add_kid(s, g)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
    end function parse_equivalence

    !> DATA objects /values/ [[,] objects /values/] ... A value is [r*]c with c
    !> an optionally signed constant (a literal, a named constant or (re, im)).
    integer function parse_data() result(s)
        integer :: set, objs, vals, e, v, r
        s = new_node(N_DATA, cur_line(), cur_col())
        p = p + 1
        do
            set = new_node(N_DATA_SET, cur_line(), cur_col())
            objs = new_node(N_ARGLIST, cur_line(), cur_col())
            vals = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(set)%a = objs
            nodes(set)%b = vals
            do
                e = parse_primary()
                call add_kid(objs, e)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op('/')
            in_data_values = .true.
            do
                if ((tk(0) == T_INT .or. tk(0) == T_NAME) .and. is_op(1, '*')) then
                    v = new_node(N_KWARG, cur_line(), cur_col())
                    r = parse_primary()
                    nodes(v)%a = r
                    p = p + 1
                    r = data_constant()
                    nodes(v)%b = r
                else
                    v = data_constant()
                end if
                call add_kid(vals, v)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            in_data_values = .false.
            call expect_op('/')
            call add_kid(s, set)
            if (tk(0) == T_EOS) exit
            if (is_op(0, ',')) p = p + 1
        end do
        call expect_eos()
    contains
        integer function data_constant() result(c)
            integer :: x
            if (is_op(0, '-') .or. is_op(0, '+')) then
                c = new_node(N_UNARY, cur_line(), cur_col())
                nodes(c)%op = merge(OP_NEG, OP_PLUS, is_op(0, '-'))
                p = p + 1
                x = parse_primary()
                nodes(c)%a = x
            else
                c = parse_primary()
            end if
        end function data_constant
    end function parse_data

    !> DIMENSION, ALLOCATABLE, PARAMETER, SAVE, INTRINSIC, TARGET, OPTIONAL or
    !> INTENT statement.
    integer function parse_attr_stmt(kw) result(s)
        character(*), intent(in) :: kw
        integer :: e, v, sh, nblocks
        s = new_node(N_ATTR, cur_line(), cur_col())
        nodes(s)%name = kw
        p = p + 1
        select case (kw)
        case ('parameter')
            call expect_op('(')
            do
                e = new_node(N_ENTITY, cur_line(), cur_col())
                nodes(e)%name = expect_name('a constant name')
                call expect_op('=')
                v = parse_expr()
                nodes(e)%a = v
                call add_kid(s, e)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
            call expect_eos()
            return
        case ('intent')
            call expect_op('(')
            if (is_word(0, 'in') .and. is_word(1, 'out')) then
                nodes(s)%ival = DECL_INTENT_INOUT
                p = p + 1
            else if (is_word(0, 'in')) then
                nodes(s)%ival = DECL_INTENT_IN
            else if (is_word(0, 'out')) then
                nodes(s)%ival = DECL_INTENT_OUT
            else if (is_word(0, 'inout')) then
                nodes(s)%ival = DECL_INTENT_INOUT
            else
                call error_here('expected IN, OUT or INOUT'//found())
            end if
            p = p + 1
            call expect_op(')')
        case ('save')
            if (tk(0) == T_EOS) then
                p = p + 1
                return
            end if
        end select
        if (is_op(0, '::')) p = p + 1
        nblocks = 0
        do
            if (kw == 'save' .and. is_op(0, '/')) then
                ! SAVE /block/: COMMON blocks are global, so always kept.
                p = p + 1
                if (expect_name('a COMMON block name') == '') continue
                call expect_op('/')
                nblocks = nblocks + 1
                if (.not. is_op(0, ',')) exit
                p = p + 1
                cycle
            end if
            e = new_node(N_ENTITY, cur_line(), cur_col())
            nodes(e)%name = expect_name('a name')
            if (is_op(0, '(')) then
                if (kw /= 'dimension' .and. kw /= 'allocatable' .and. kw /= 'target' .and. kw /= 'pointer') &
                    call error_here('a shape is not allowed in a '//upper_kw(kw)//' statement')
                sh = parse_shape()
                nodes(e)%b = sh
            else if (kw == 'dimension') then
                call error_here('DIMENSION needs a shape for "'//nodes(e)%name//'"')
            end if
            call add_kid(s, e)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
        ! (Only blocks, not SAVE of everything: a COMMON statement of none.)
        if (nblocks > 0 .and. nkids(s) == 0) s = new_node(N_COMMON, nodes(s)%line, nodes(s)%col)
    end function parse_attr_stmt

    !> Merge the attribute statements of the specification part of unit into
    !> its type declarations: each declaration is split into one per entity,
    !> attribute statements set the entity's attributes and move its
    !> declaration to the statement (so that a PARAMETER value or a DIMENSION
    !> may use constants defined before it). A name with no type
    !> declaration gets a BASE_IMPLICIT one. nd dummies (from args) keep SAVE off.
    !> Declaration d, of entity e alone, given e's length of its own (from
    !> name*n, in d of e): n, or assumed length for the node "*"; the
    !> length the statement had (and its * or :) is not e's.
    subroutine own_length(d, e)
        integer, value :: d, e
        integer :: x
        x = nodes(e)%d
        nodes(e)%d = 0
        nodes(d)%ival = iand(nodes(d)%ival, not(int(DECL_LEN_STAR + DECL_LEN_COLON, kind=i8)))
        if (nodes(x)%kind == N_NAME .and. nodes(x)%name == '*') then
            nodes(d)%c = 0
            nodes(d)%ival = ior(nodes(d)%ival, int(DECL_LEN_STAR, kind=i8))
        else
            nodes(d)%c = x
        end if
    end subroutine own_length

    subroutine normalize_spec(unit, args)
        integer, value :: unit, args
        integer, allocatable :: list(:), out(:)
        integer :: n, i, j, k, s, e, d, nl, no, spec_end, m
        logical :: save_all, data_split
        !> DATA objects with no declaration (typed implicitly).
        integer, allocatable :: undeclared(:)
        data_split = .false.
        allocate (undeclared(0))
        n = nkids(unit)
        if (n == 0) return
        spec_end = n + 1
        do i = 1, n
            select case (nodes(kid(unit, i))%kind)
            case (N_USE, N_IMPLICIT_NONE, N_DECL, N_TYPEDEF, N_ACCESS, N_ATTR, N_DATA, N_INTERFACE, N_ENUM_TYPE, N_EQUIV, &
                  N_COMMON, N_NAMELIST)
            case default
                spec_end = i
                exit
            end select
        end do
        call data_saves()
        if (size(undeclared) > 0) call declare_undeclared()
        if (.not. any_attr() .and. .not. own_lengths() .and. .not. data_split) return
        allocate (list(4*n + 4), out(4*n + 4))
        nl = 0
        do i = 1, spec_end - 1
            s = kid(unit, i)
            if (nodes(s)%kind == N_DECL .and. nkids(s) > 1) then
                do j = 1, nkids(s)
                    d = new_node(N_DECL, nodes(s)%line, nodes(s)%col)
                    nodes(d) = nodes(s)
                    nodes(d)%nk = 0
                    deallocate (nodes(d)%kids)
                    call add_kid(d, kid(s, j))
                    ! (CHARACTER name*n of a length of its own; name*(*)
                    ! assumed length, its d the node "*".)
                    if (nodes(kid(s, j))%d /= 0) call own_length(d, kid(s, j))
                    call push(list, nl, d)
                end do
            else
                call push(list, nl, s)
            end if
        end do
        no = 0
        save_all = .false.
        do i = 1, nl
            s = list(i)
            if (nodes(s)%kind == N_COMMON) then
                call push(out, no, s)
                call common_shapes(s)
                cycle
            end if
            if (nodes(s)%kind /= N_ATTR) then
                call push(out, no, s)
                cycle
            end if
            if (nodes(s)%name == 'save' .and. nkids(s) == 0) then
                save_all = .true.
                cycle
            end if
            if (nodes(s)%name == 'intrinsic') then
                ! (Kept: it hides an entity of that name of the host.)
                call push(out, no, s)
                cycle
            end if
            if (nodes(s)%name == 'external') then
                ! Marks a declaration as giving the type of an external function.
                do j = 1, nkids(s)
                    k = find_decl(nodes(kid(s, j))%name)
                    call attribute_statement(s, kid(s, j), k)
                    if (k == 0) then
                        ! No type: an attribute-only declaration (of a subroutine).
                        k = new_node(N_DECL, nodes(kid(s, j))%line, nodes(kid(s, j))%col)
                        nodes(k)%op = BASE_IMPLICIT
                        m = new_node(N_ENTITY, nodes(kid(s, j))%line, nodes(kid(s, j))%col)
                        nodes(m)%name = nodes(kid(s, j))%name
                        call add_kid(k, m)
                        call push(out, no, k)
                    end if
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_EXTERNAL, kind=i8))
                end do
                cycle
            end if
            do j = 1, nkids(s)
                e = kid(s, j)
                k = find_decl(nodes(e)%name)
                call attribute_statement(s, e, k)
                ! VOLATILE for a variable of the host or of a module, which has
                ! no effect in sfort.
                if (k == 0 .and. nodes(s)%name == 'volatile') cycle
                if (k == 0) then
                    k = new_node(N_DECL, nodes(e)%line, nodes(e)%col)
                    nodes(k)%op = BASE_IMPLICIT
                    m = new_node(N_ENTITY, nodes(e)%line, nodes(e)%col)
                    nodes(m)%name = nodes(e)%name
                    call add_kid(k, m)
                    call push(out, no, k)
                    ! (Made after data_saves: SAVEd here if DATA gives it values.)
                    if (saved_by_data(nodes(e)%name) .and. .not. is_arg(nodes(e)%name)) &
                        nodes(k)%ival = ior(nodes(k)%ival, int(DECL_SAVE, kind=i8))
                end if
                d = kid(k, 1)
                select case (nodes(s)%name)
                case ('parameter')
                    if (nodes(d)%a /= 0) call die(nodes(e)%line, nodes(e)%col, '"'//nodes(e)%name// &
                                                  '" already has a value', EXIT_SOURCE_ERROR)
                    nodes(d)%a = nodes(e)%a
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_PARAMETER, kind=i8))
                case ('dimension')
                    if (nodes(d)%b /= 0 .or. nodes(k)%b /= 0) call die(nodes(e)%line, nodes(e)%col, &
                                                                       'the shape of "'//nodes(e)%name//'" is given twice', &
                                                                       EXIT_SOURCE_ERROR)
                    nodes(d)%b = nodes(e)%b
                case ('allocatable')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_ALLOCATABLE, kind=i8))
                    if (nodes(e)%b /= 0) nodes(d)%b = nodes(e)%b
                case ('target')
                    if (nodes(e)%b /= 0) nodes(d)%b = nodes(e)%b
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_TARGET, kind=i8))
                case ('pointer')
                    if (nodes(e)%b /= 0) nodes(d)%b = nodes(e)%b
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_POINTER, kind=i8))
                case ('save')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_SAVE, kind=i8))
                case ('optional')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_OPTIONAL, kind=i8))
                case ('value')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_VALUE, kind=i8))
                case ('volatile')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_VOLATILE, kind=i8))
                case ('contiguous')
                    if (iand(nodes(k)%ival, int(DECL_CONTIGUOUS, kind=i8)) /= 0) call die(nodes(e)%line, nodes(e)%col, &
                        'CONTIGUOUS is given twice for "'//nodes(e)%name//'"', EXIT_SOURCE_ERROR)
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_CONTIGUOUS, kind=i8))
                case ('intent')
                    if (iand(nodes(k)%ival, int(DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT, kind=i8)) /= 0) &
                        call die(nodes(e)%line, nodes(e)%col, 'the INTENT of "'//nodes(e)%name//'" is given twice', &
                                 EXIT_SOURCE_ERROR)
                    nodes(k)%ival = ior(nodes(k)%ival, nodes(s)%ival)
                end select
                ! A declaration seen already moves here, after the constants its
                ! value or shape may use.
                if (in_out(k)) then
                    call remove(out, no, k)
                    call push(out, no, k)
                end if
            end do
        end do
        if (save_all) then
            if (nodes(unit)%kind == N_FUNCTION) nodes(unit)%ival = ior(nodes(unit)%ival, int(FN_SAVE_ALL, kind=i8))
            do i = 1, no
                s = out(i)
                if (nodes(s)%kind /= N_DECL) cycle
                if (iand(nodes(s)%ival, int(DECL_PARAMETER, kind=i8)) /= 0) cycle
                if (is_arg(nodes(kid(s, 1))%name)) cycle
                ! (Not an object of a COMMON block, which may not have the
                ! SAVE attribute: the block is saved, F2018 8.5.16.)
                if (in_common_stmt(nodes(kid(s, 1))%name)) cycle
                nodes(s)%ival = ior(nodes(s)%ival, int(DECL_SAVE, kind=i8))
            end do
        end if
        ! DATA objects declared with dummies: SAVEd now, alone.
        if (data_split) then
            do i = 1, no
                s = out(i)
                if (nodes(s)%kind /= N_DECL) cycle
                if (nkids(s) /= 1) cycle
                if (is_arg(nodes(kid(s, 1))%name)) cycle
                if (saved_by_data(nodes(kid(s, 1))%name)) nodes(s)%ival = ior(nodes(s)%ival, int(DECL_SAVE, kind=i8))
            end do
        end if
        do i = spec_end, n
            call push(out, no, kid(unit, i))
        end do
        nodes(unit)%kids = out(1:no)
        nodes(unit)%nk = no
    contains
        !> Whether name is an object of a COMMON statement of the unit.
        logical function in_common_stmt(name) result(yes)
            character(*), intent(in) :: name
            integer :: q, g, t, w
            yes = .false.
            do q = 1, n
                t = kid(unit, q)
                if (nodes(t)%kind /= N_COMMON) cycle
                do g = 1, nkids(t)
                    if (any([(nodes(kid(kid(t, g), w))%name == name, w=1, nkids(kid(t, g)))])) yes = .true.
                end do
            end do
        end function in_common_stmt

        !> A variable given a value by DATA is SAVEd, as by an initializer.
        subroutine data_saves()
            integer :: q, t, w, x
            ! DATA may also appear among the executable statements.
            do q = 1, n
                t = kid(unit, q)
                if (nodes(t)%kind /= N_DATA) cycle
                do w = 1, nkids(t)
                    do x = 1, nkids(nodes(kid(t, w))%a)
                        call save_object(kid(nodes(kid(t, w))%a, x))
                    end do
                end do
            end do
            ! The objects that share storage with one by EQUIVALENCE, too.
            do q = 1, n
                t = kid(unit, q)
                if (nodes(t)%kind /= N_EQUIV) cycle
                do w = 1, nkids(t)
                    if (.not. any([(data_object(nodes(kid(kid(t, w), x))%name), x=1, nkids(kid(t, w)))])) cycle
                    do x = 1, nkids(kid(t, w))
                        if (.not. data_object(nodes(kid(kid(t, w), x))%name)) call save_object(kid(kid(t, w), x))
                    end do
                end do
            end do
        end subroutine data_saves

        recursive subroutine save_object(o)
            integer, value :: o
            integer :: q, t, y
            logical :: declared
            if (nodes(o)%kind == N_IMPLIED_DO) then
                do q = 1, nkids(o)
                    call save_object(kid(o, q))
                end do
                return
            end if
            declared = .false.
            do q = 1, spec_end - 1
                t = kid(unit, q)
                if (nodes(t)%kind /= N_DECL) cycle
                do y = 1, nkids(t)
                    if (nodes(kid(t, y))%name /= nodes(o)%name) cycle
                    declared = .true.
                    ! (Declared with others, which are not SAVEd, such as a
                    ! dummy or a function: split first.)
                    if (nkids(t) > 1) then
                        data_split = .true.
                    else
                        nodes(t)%ival = ior(nodes(t)%ival, int(DECL_SAVE, kind=i8))
                    end if
                end do
            end do
            if (declared .or. nodes(o)%kind /= N_NAME) return
            if (is_arg(nodes(o)%name)) return
            ! (Not one an attribute statement, COMMON or EQUIVALENCE names,
            ! which declare it in their own way.)
            do q = 1, n
                t = kid(unit, q)
                select case (nodes(t)%kind)
                case (N_ATTR, N_COMMON, N_EQUIV)
                    if (names_in(t, nodes(o)%name)) return
                end select
            end do
            do q = 1, size(undeclared)
                if (nodes(kid(undeclared(q), 1))%name == nodes(o)%name) return
            end do
            t = new_node(N_DECL, nodes(o)%line, nodes(o)%col)
            nodes(t)%op = BASE_IMPLICIT
            nodes(t)%ival = int(DECL_SAVE, kind=i8)
            y = new_node(N_ENTITY, nodes(o)%line, nodes(o)%col)
            nodes(y)%name = nodes(o)%name
            call add_kid(t, y)
            undeclared = [undeclared, t]
        end subroutine save_object

        !> Whether name is that of node t or of a node under it.
        recursive logical function names_in(t, name) result(yes)
            integer, value :: t
            character(*), intent(in) :: name
            integer :: q
            yes = .false.
            if (t <= 0) return
            if (allocated(nodes(t)%name)) yes = nodes(t)%name == name
            if (.not. yes) yes = names_in(nodes(t)%a, name) .or. names_in(nodes(t)%b, name)
            do q = 1, nkids(t)
                if (yes) return
                yes = names_in(kid(t, q), name)
            end do
        end function names_in

        !> Declarations (SAVE, typed implicitly) of the DATA objects that have
        !> none, before the first DATA statement (or the first executable
        !> statement).
        subroutine declare_undeclared()
            integer :: q, at
            integer, allocatable :: ks(:)
            at = spec_end
            do q = 1, spec_end - 1
                if (nodes(kid(unit, q))%kind == N_DATA) then
                    at = q
                    exit
                end if
            end do
            ks = [nodes(unit)%kids(1:at - 1), undeclared, nodes(unit)%kids(at:n)]
            nodes(unit)%kids = ks
            nodes(unit)%nk = size(ks)
            n = size(ks)
            spec_end = spec_end + size(undeclared)
        end subroutine declare_undeclared

        !> Whether name is SAVEd by DATA: an object of a DATA statement of the
        !> unit, or one that shares storage with one by EQUIVALENCE.
        logical function saved_by_data(name) result(yes)
            character(*), intent(in) :: name
            integer :: q, w, x, t
            yes = data_object(name)
            if (yes) return
            do q = 1, n
                t = kid(unit, q)
                if (nodes(t)%kind /= N_EQUIV) cycle
                do w = 1, nkids(t)
                    if (.not. any([(nodes(kid(kid(t, w), x))%name == name, x=1, nkids(kid(t, w)))])) cycle
                    if (any([(data_object(nodes(kid(kid(t, w), x))%name), x=1, nkids(kid(t, w)))])) yes = .true.
                end do
            end do
        end function saved_by_data

        !> Whether name is an object of a DATA statement of the unit.
        logical function data_object(name) result(yes)
            character(*), intent(in) :: name
            integer :: q, w, x
            yes = .false.
            do q = 1, n
                if (nodes(kid(unit, q))%kind /= N_DATA) cycle
                do w = 1, nkids(kid(unit, q))
                    do x = 1, nkids(nodes(kid(kid(unit, q), w))%a)
                        if (named_in(kid(nodes(kid(kid(unit, q), w))%a, x), name)) yes = .true.
                    end do
                end do
            end do
        end function data_object

        recursive logical function named_in(o, name) result(yes)
            integer, value :: o
            character(*), intent(in) :: name
            integer :: q
            yes = .false.
            if (nodes(o)%kind == N_IMPLIED_DO) then
                do q = 1, nkids(o)
                    if (named_in(kid(o, q), name)) yes = .true.
                end do
                return
            end if
            yes = nodes(o)%name == name
        end function named_in

        logical function any_attr()
            integer :: q, g, x
            any_attr = .false.
            do q = 1, spec_end - 1
                if (nodes(kid(unit, q))%kind == N_ATTR) any_attr = .true.
                ! (So do shapes given in COMMON statements.)
                if (nodes(kid(unit, q))%kind == N_COMMON) then
                    do g = 1, nkids(kid(unit, q))
                        do x = 1, nkids(kid(kid(unit, q), g))
                            if (nodes(kid(kid(kid(unit, q), g), x))%b /= 0) any_attr = .true.
                        end do
                    end do
                end if
            end do
        end function any_attr

        !> Whether a declaration has CHARACTER entities of lengths of their own.
        logical function own_lengths()
            integer :: q, w
            own_lengths = .false.
            do q = 1, spec_end - 1
                if (nodes(kid(unit, q))%kind /= N_DECL) cycle
                do w = 1, nkids(kid(unit, q))
                    if (nodes(kid(kid(unit, q), w))%d /= 0) own_lengths = .true.
                end do
            end do
        end function own_lengths

        !> The shapes in COMMON statement s, COMMON /b/ x(n), as by DIMENSION.
        subroutine common_shapes(s)
            integer, value :: s
            integer :: g, q, x, k, d, m
            do g = 1, nkids(s)
                do q = 1, nkids(kid(s, g))
                    x = kid(kid(s, g), q)
                    if (nodes(x)%b == 0) cycle
                    k = find_decl(nodes(x)%name)
                    if (k == 0) then
                        k = new_node(N_DECL, nodes(x)%line, nodes(x)%col)
                        nodes(k)%op = BASE_IMPLICIT
                        m = new_node(N_ENTITY, nodes(x)%line, nodes(x)%col)
                        nodes(m)%name = nodes(x)%name
                        call add_kid(k, m)
                        call push(out, no, k)
                    end if
                    d = kid(k, 1)
                    if (nodes(d)%b /= 0 .or. nodes(k)%b /= 0) call die(nodes(x)%line, nodes(x)%col, &
                                                                       'the shape of "'//nodes(x)%name// &
                                                                       '" is given twice', EXIT_SOURCE_ERROR)
                    nodes(d)%b = nodes(x)%b
                    nodes(x)%b = 0
                    if (in_out(k)) then
                        call remove(out, no, k)
                        call push(out, no, k)
                    end if
                end do
            end do
        end subroutine common_shapes

        subroutine push(a, na, v)
            integer, allocatable, intent(inout) :: a(:)
            integer, intent(inout) :: na
            integer, value :: v
            integer, allocatable :: t(:)
            if (na == size(a)) then
                allocate (t(2*na))
                t(1:na) = a(1:na)
                call move_alloc(t, a)
            end if
            na = na + 1
            a(na) = v
        end subroutine push

        subroutine remove(a, na, v)
            integer, intent(inout) :: a(:)
            integer, intent(inout) :: na
            integer, value :: v
            integer :: q
            do q = 1, na
                if (a(q) == v) then
                    a(q:na - 1) = a(q + 1:na)
                    na = na - 1
                    return
                end if
            end do
        end subroutine remove

        !> The single-entity declaration of name, among those seen or to come.
        integer function find_decl(name) result(dd)
            character(*), intent(in) :: name
            integer :: q
            do q = 1, no
                dd = out(q)
                if (nodes(dd)%kind == N_DECL) then
                    if (nodes(kid(dd, 1))%name == name) return
                end if
            end do
            do q = i + 1, nl
                dd = list(q)
                if (nodes(dd)%kind == N_DECL) then
                    if (nodes(kid(dd, 1))%name == name) return
                end if
            end do
            dd = 0
        end function find_decl

        !> `-Wattribute-statement`: attribute statement st gives entity e,
        !> declared by type declaration dd (0: none), an attribute its type
        !> declaration could give, as in integer, optional :: c. Not for an
        !> implicitly typed entity, which has no type declaration to give it.
        subroutine attribute_statement(st, e, dd)
            integer, value :: st, e, dd
            character(:), allocatable :: kw
            if (.not. warning_on(W_ATTRIBUTE_STATEMENT)) return
            if (dd == 0) return
            if (nodes(dd)%op == BASE_IMPLICIT) return
            kw = upper_kw(nodes(st)%name)
            call warning(W_ATTRIBUTE_STATEMENT, nodes(e)%line, nodes(e)%col, kw//' statement for "'// &
                         nodes(e)%name//'", declared at line '//int_text(local_line(nodes(dd)%line))// &
                         ': give the attribute in its type declaration')
        end subroutine attribute_statement

        logical function in_out(dd)
            integer, value :: dd
            in_out = any(out(1:no) == dd)
        end function in_out

        logical function is_arg(name)
            character(*), intent(in) :: name
            integer :: q
            is_arg = .false.
            if (args == 0) return
            do q = 1, nkids(args)
                if (nodes(kid(args, q))%name == name) is_arg = .true.
            end do
        end function is_arg
    end subroutine normalize_spec

    !> Whether lengths a and b (nodes; 0 for "*") are the same: the same node,
    !> or the same INTEGER literal.
    logical function same_length(a, b)
        integer, value :: a, b
        same_length = a == b
        if (same_length .or. a <= 0 .or. b <= 0) return
        if (nodes(a)%kind == N_INT .and. nodes(b)%kind == N_INT) same_length = nodes(a)%name == nodes(b)%name
    end function same_length

    !> A type declaration statement (INTEGER, REAL, ..., TYPE(t), CLASS(t),
    !> PROCEDURE(...)): an N_DECL node with the base type and kind (and
    !> CHARACTER length) in its fields, the attributes as DECL_ bits in ival,
    !> and an N_ENTITY kid for each name with its dimensions, length and
    !> initial value.
    !> The values of an old-style initialization, after its first "/" (as in
    !> DATA: constants, signed, and repeats r*c, then "/"): the initializer of
    !> an entity, an array (is_array) of the declaration's type (base, kind,
    !> len) given an array constructor of them, or one value given alone.
    integer function old_style_init(is_array, base, kind_expr, len_expr) result(init)
        logical, intent(in) :: is_array
        integer, value :: base, kind_expr, len_expr
        integer :: v, r, n, j, nvals
        integer, allocatable :: vals(:), reps(:)
        character(:), allocatable :: count_text
        allocate (vals(0), reps(0))
        in_data_values = .true.
        do
            n = 1
            if (tk(0) == T_INT .and. is_op(1, '*')) then
                count_text = tx(0)
                read (count_text, *) n
                p = p + 2
            else if (tk(0) == T_NAME .and. is_op(1, '*')) then
                call error_here('a repeat count of old-style initialization that is a named constant'// &
                                ' is not supported yet; write a DATA statement')
            end if
            v = init_constant()
            vals = [vals, v]
            reps = [reps, n]
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        in_data_values = .false.
        call expect_op('/')
        if (size(vals) == 1 .and. (reps(1) == 1 .or. is_array)) then
            ! (n /1/, or a(100) /100*1/: every element.)
            init = vals(1)
            return
        end if
        if (.not. is_array) call error_here('more than one value initializes a scalar')
        if (base /= BASE_INTEGER .and. base /= BASE_REAL .and. base /= BASE_LOGICAL .and. &
            base /= BASE_COMPLEX .and. base /= BASE_CHARACTER .and. base /= BASE_DOUBLE) &
            call error_here('old-style initialization of an array of this type is not supported yet;'// &
                            ' write a DATA statement')
        init = new_node(N_ARRAY_CONS, nodes(vals(1))%line, nodes(vals(1))%col)
        nodes(init)%op = base
        nodes(init)%a = kind_expr
        nodes(init)%b = len_expr
        nvals = 0
        do j = 1, size(vals)
            do r = 1, reps(j)
                if (r == 1) then
                    call add_kid(init, vals(j))
                else
                    call add_kid(init, clone(vals(j)))
                end if
                nvals = nvals + 1
            end do
        end do
    contains
        integer function init_constant() result(c)
            integer :: x
            if (is_op(0, '-') .or. is_op(0, '+')) then
                c = new_node(N_UNARY, cur_line(), cur_col())
                nodes(c)%op = merge(OP_NEG, OP_PLUS, is_op(0, '-'))
                p = p + 1
                x = parse_primary()
                nodes(c)%a = x
            else
                c = parse_primary()
            end if
        end function init_constant
    end function old_style_init

    integer function parse_declaration() result(s)
        integer :: base, kind_expr, e, init, line, col, attrs, dims, sh, len_expr, len_flags, targs, ent_len
        logical :: has_colons, is_class, ent_star, seen_plain, len_from_entity, wrapped
        character(:), allocatable :: attr, tname
        integer :: rexpr, codims
        seen_plain = .false.
        len_from_entity = .false.
        ent_len = 0
        line = cur_line()
        col = cur_col()
        kind_expr = 0
        targs = 0
        is_class = tx(0) == 'class' .or. tx(0) == 'classof'
        base = 0
        if (tx(0) == 'typeof' .or. tx(0) == 'classof') then
            base = BASE_TYPEOF
            p = p + 1
            call expect_op('(')
            tname = expect_name('the name of a data object')
            if (.not. is_op(0, ')')) call error_here('TYPEOF and CLASSOF of anything but a name are not '// &
                                                     'supported yet')
            call expect_op(')')
            p = p - 1
        end if
        if (tx(0) == 'procedure') then
            base = BASE_PROCEDURE
            p = p + 1
            call expect_op('(')
            tname = ''
            if (is_word(0, 'type') .and. is_op(1, '(') .and. tk(2) == T_NAME) then
                if (any(tx(2) == [character(15) :: 'integer', 'real', 'logical', 'complex', 'double', &
                                  'doubleprecision', 'doublecomplex'])) then
                    ! PROCEDURE(TYPE(intrinsic-type-spec)) (F2008): as the type.
                    call std_require(2008, 'TYPE(intrinsic-type-spec)', cur_line(), cur_col())
                    p = p + 2
                    tname = proc_type_name()
                    call expect_op(')')
                end if
            end if
            if (len(tname) == 0 .and. .not. is_op(0, ')')) then
                if (any(tx(0) == [character(15) :: 'integer', 'real', 'logical', 'complex', 'double', &
                                  'doubleprecision', 'doublecomplex'])) then
                    tname = proc_type_name()
                else
                    tname = expect_name('an interface name')
                end if
            end if
            call expect_op(')')
            p = p - 1
        end if
        if (base /= BASE_PROCEDURE .and. base /= BASE_TYPEOF) then
        select case (tx(0))
        case ('integer'); base = BASE_INTEGER
        case ('real'); base = BASE_REAL
        case ('logical'); base = BASE_LOGICAL
        case ('character'); base = BASE_CHARACTER
        case ('type', 'class'); base = BASE_DERIVED
        case ('complex'); base = BASE_COMPLEX
        case ('doublecomplex'); base = BASE_DCOMPLEX
        case default; base = BASE_DOUBLE
        end select
        end if
        if (base /= BASE_PROCEDURE .and. base /= BASE_TYPEOF) tname = ''
        wrapped = .false.
        if (base == BASE_DERIVED) then
            p = p + 1
            call expect_op('(')
            if (.not. is_class .and. any(tx(0) == [character(15) :: 'integer', 'real', 'logical', 'character', &
                                                   'complex', 'double', 'doubleprecision', 'doublecomplex'])) then
                ! TYPE(intrinsic-type-spec) (F2008): TYPE(REAL(KIND=8)) is REAL(KIND=8).
                wrapped = .true.
                select case (tx(0))
                case ('integer'); base = BASE_INTEGER
                case ('real'); base = BASE_REAL
                case ('logical'); base = BASE_LOGICAL
                case ('character'); base = BASE_CHARACTER
                case ('complex'); base = BASE_COMPLEX
                case ('doublecomplex'); base = BASE_DCOMPLEX
                case default; base = BASE_DOUBLE
                end select
            else if (is_op(0, '*')) then
                ! CLASS(*): unlimited polymorphic.
                if (.not. is_class) call error_here('only CLASS can be (*)')
                tname = '*'
                p = p + 1
            else
                tname = expect_name('a type name')
                if (is_op(0, '(')) targs = parse_type_params()
            end if
            if (.not. wrapped) then
                call expect_op(')')
                p = p - 1
            end if
        end if
        if (is_word(0, 'double')) then
            p = p + 1
            if (is_word(0, 'complex')) then
                base = BASE_DCOMPLEX
            else if (.not. is_word(0, 'precision')) then
                call error_here('expected PRECISION or COMPLEX after DOUBLE')
            end if
        end if
        p = p + 1
        len_expr = 0
        len_flags = 0
        if (base == BASE_CHARACTER) then
            call parse_char_selector(kind_expr, len_expr, len_flags)
        else if (base == BASE_DERIVED .or. base == BASE_PROCEDURE .or. base == BASE_TYPEOF) then
            continue
        else if (base /= BASE_DOUBLE .and. base /= BASE_DCOMPLEX) then
            if (is_op(0, '*')) then
                ! REAL*8, INTEGER*4, LOGICAL*1, COMPLEX*16 (an extension of
                ! old code): the size in bytes, for COMPLEX twice the kind.
                kind_expr = star_kind(base)
            else if (is_op(0, '(')) then
                p = p + 1
                if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                if (is_word(0, 'len') .and. is_op(1, '=')) call error_here('LEN is only valid for CHARACTER')
                kind_expr = parse_expr()
                call expect_op(')')
            end if
        end if
        if (wrapped) call expect_op(')')
        attrs = len_flags
        if (is_class) attrs = ior(attrs, DECL_CLASS)
        codims = 0
        dims = 0
        do while (is_op(0, ','))
            p = p + 1
            attr = expect_name('an attribute')
            if (std_level > 0) then
                select case (attr)
                case ('value', 'volatile', 'protected', 'asynchronous', 'bind')
                    call std_require(2003, 'the '//upper_kw(attr)//' attribute', cur_line(), cur_col())
                case ('contiguous', 'codimension')
                    call std_require(2008, 'the '//upper_kw(attr)//' attribute', cur_line(), cur_col())
                case ('rank')
                    call std_require(2023, 'the RANK attribute', cur_line(), cur_col())
                case ('kind', 'len')
                    call std_require(2003, 'type parameters (KIND and LEN)', cur_line(), cur_col())
                end select
            end if
            select case (attr)
            case ('parameter')
                attrs = ior(attrs, DECL_PARAMETER)
            case ('allocatable')
                attrs = ior(attrs, DECL_ALLOCATABLE)
            case ('dimension')
                if (dims /= 0) call error_here('DIMENSION is given twice')
                dims = parse_shape()
            case ('target')
                attrs = ior(attrs, DECL_TARGET)
            case ('optional')
                attrs = ior(attrs, DECL_OPTIONAL)
            case ('protected')
                attrs = ior(attrs, DECL_PROTECTED)
            case ('save')
                attrs = ior(attrs, DECL_SAVE)
            case ('value')
                attrs = ior(attrs, DECL_VALUE)
            case ('volatile')
                attrs = ior(attrs, DECL_VOLATILE)
            case ('contiguous')
                if (iand(attrs, DECL_CONTIGUOUS) /= 0) call error_here('CONTIGUOUS is given twice')
                attrs = ior(attrs, DECL_CONTIGUOUS)
            case ('intent')
                call expect_op('(')
                if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                    call error_here('INTENT is given twice')
                if (is_word(0, 'in') .and. is_word(1, 'out')) then
                    attrs = ior(attrs, DECL_INTENT_INOUT)
                    p = p + 1
                else if (is_word(0, 'in')) then
                    attrs = ior(attrs, DECL_INTENT_IN)
                else if (is_word(0, 'out')) then
                    attrs = ior(attrs, DECL_INTENT_OUT)
                else if (is_word(0, 'inout')) then
                    attrs = ior(attrs, DECL_INTENT_INOUT)
                else
                    call error_here('expected IN, OUT or INOUT'//found())
                end if
                p = p + 1
                call expect_op(')')
            case ('private')
                if (iand(attrs, DECL_PUBLIC + DECL_PRIVATE) /= 0) call error_here('PUBLIC or PRIVATE is given twice')
                attrs = ior(attrs, DECL_PRIVATE)
            case ('public')
                if (iand(attrs, DECL_PUBLIC + DECL_PRIVATE) /= 0) call error_here('PUBLIC or PRIVATE is given twice')
                attrs = ior(attrs, DECL_PUBLIC)
            case ('pointer')
                attrs = ior(attrs, DECL_POINTER)
            case ('kind')
                ! A type parameter (in a parameterized derived type).
                attrs = ior(attrs, DECL_KIND)
            case ('len')
                attrs = ior(attrs, DECL_LEN)
            case ('external')
                attrs = ior(attrs, DECL_EXTERNAL)
            case ('nopass')
                if (base /= BASE_PROCEDURE) call error_here('NOPASS is only for procedure pointer components')
                attrs = ior(attrs, DECL_NOPASS)
            case ('codimension')
                if (.not. is_op(0, '[')) call error_here('expected [ after CODIMENSION')
                codims = parse_coshape()
            case ('rank')
                ! RANK(n) (F2023): n deferred or assumed dimensions, as
                ! DIMENSION(:, ...); a named constant n is found later.
                if (dims /= 0) call error_here('DIMENSION and RANK cannot both be given')
                call expect_op('(')
                rexpr = parse_expr()
                call expect_op(')')
                dims = new_node(N_SHAPE, nodes(rexpr)%line, nodes(rexpr)%col)
                nodes(dims)%ival = 2
                nodes(dims)%a = rexpr
                call rank_shape(dims)
                if (nodes(dims)%ival == 3) dims = 0
            case ('bind')
                p = p - 1
                call parse_bind_spec()
                attrs = ior(attrs, DECL_BIND)
            case ('pass')
                if (base /= BASE_PROCEDURE) call error_here('PASS is only for procedure pointer components')
                if (is_op(0, '(')) call error_here('PASS(name) for procedure pointer components is not supported yet')
                attrs = ior(attrs, DECL_PASS)
            case default
                call error_here('the '//upper_kw(attr)//' attribute is not supported yet')
            end select
        end do
        has_colons = is_op(0, '::')
        if (has_colons) p = p + 1
        s = new_node(N_DECL, line, col)
        nodes(s)%op = base
        nodes(s)%a = kind_expr
        nodes(s)%b = dims
        nodes(s)%c = len_expr
        nodes(s)%d = targs
        nodes(s)%ival = attrs
        if (base == BASE_DERIVED .or. base == BASE_PROCEDURE .or. base == BASE_TYPEOF) nodes(s)%name = tname
        do
            if (tk(0) /= T_NAME) call error_here('expected a variable name'//found())
            e = new_node(N_ENTITY, cur_line(), cur_col())
            nodes(e)%name = tx(0)
            p = p + 1
            if (is_op(0, '(')) then
                sh = parse_shape()
                nodes(e)%b = sh
            end if
            ! A coarray: its codimensions.
            if (is_op(0, '[')) then
                call set_c(e, parse_coshape())
            else
                nodes(e)%c = codims
            end if
            if (is_op(0, '*')) then
                ! CHARACTER name*n or name(dims)*n: the length of the
                ! declaration, when its entities all have that length.
                if (base /= BASE_CHARACTER) call error_here('only a CHARACTER entity can have a length, as in name*n')
                p = p + 1
                ent_star = .false.
                if (is_op(0, '(')) then
                    p = p + 1
                    if (is_op(0, '*')) then
                        ent_star = .true.
                        ent_len = 0
                        p = p + 1
                    else
                        ent_len = parse_expr()
                    end if
                    call expect_op(')')
                else
                    ent_len = parse_primary()
                end if
                if (nodes(s)%c == 0 .and. iand(int(nodes(s)%ival), DECL_LEN_STAR + DECL_LEN_COLON) == 0 .and. &
                    .not. seen_plain) then
                    nodes(s)%c = ent_len
                    if (ent_star) nodes(s)%ival = ior(nodes(s)%ival, int(DECL_LEN_STAR, kind=i8))
                    len_from_entity = .true.
                else if (.not. (len_from_entity .and. same_length(nodes(s)%c, ent_len) .and. &
                                (ent_star .eqv. iand(int(nodes(s)%ival), DECL_LEN_STAR) /= 0))) then
                    ! A length of its own: d, for normalize_spec, which
                    ! gives the entity a declaration of its own (name*(*):
                    ! a node "*", assumed length).
                    if (ent_star) then
                        call set_d(e, new_node(N_NAME, cur_line(), cur_col()))
                        nodes(nodes(e)%d)%name = '*'
                    else
                        nodes(e)%d = ent_len
                    end if
                end if
            else if (base == BASE_CHARACTER) then
                if (len_from_entity) then
                    ! (The declaration's length, 1, after name*n set it.)
                    call set_d(e, new_node(N_INT, cur_line(), cur_col()))
                    nodes(nodes(e)%d)%name = '1'
                    nodes(nodes(e)%d)%ival = 1
                end if
                seen_plain = .true.
            end if
            if (is_op(0, '=>')) then
                if (.not. has_colons) call error_here('an initializer requires "::" in the declaration')
                if (iand(attrs, DECL_POINTER) == 0) call error_here('only a POINTER can be initialized with =>')
                p = p + 1
                init = parse_expr()
                ! (=> null(), or => t: a target, F2008, or for a procedure
                ! pointer a procedure.)
                if (nodes(init)%kind == N_CALL .and. nodes(init)%name == 'null' .and. nkids(init) > 0) &
                    call error_here('a pointer is initialized with "=> null()" or a target')
                nodes(e)%a = init
                nodes(e)%ival = 1
            else if (is_op(0, '=')) then
                if (.not. has_colons) call error_here('an initializer requires "::" in the declaration')
                if (iand(attrs, DECL_POINTER) /= 0) call error_here('a pointer is initialized with "=> null()"')
                p = p + 1
                init = parse_expr()
                nodes(e)%a = init
            else if (is_op(0, '/') .and. .not. has_colons) then
                ! Old-style initialization, integer n /1/ (an extension):
                ! as DATA, the values given an initializer.
                call std_extension('old-style initialization, as in INTEGER n /1/,', cur_line(), cur_col())
                if (iand(attrs, DECL_PARAMETER + DECL_POINTER + DECL_ALLOCATABLE) /= 0) &
                    call error_here('old-style initialization is for variables, not PARAMETERs, POINTERs or ALLOCATABLEs')
                p = p + 1
                init = old_style_init(nodes(e)%b /= 0 .or. dims /= 0, base, kind_expr, len_expr)
                nodes(e)%a = init
            else if (iand(attrs, DECL_PARAMETER) /= 0) then
                call error_here('PARAMETER "'//nodes(e)%name//'" requires an initializer')
            end if
            call add_kid(s, e)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
    contains
        !> An intrinsic type as the interface of PROCEDURE( ) (at its name):
        !> the name (DOUBLE PRECISION as doubleprecision), its kind in kind_expr.
        function proc_type_name() result(nm)
            character(:), allocatable :: nm
            integer :: b
            nm = tx(0)
            p = p + 1
            if (nm == 'double') then
                if (is_word(0, 'precision')) then
                    nm = 'doubleprecision'
                else if (is_word(0, 'complex')) then
                    nm = 'doublecomplex'
                else
                    call error_here('expected PRECISION or COMPLEX after DOUBLE')
                end if
                p = p + 1
            end if
            if (nm == 'doubleprecision' .or. nm == 'doublecomplex') return
            if (is_op(0, '*')) then
                b = merge(BASE_COMPLEX, BASE_INTEGER, nm == 'complex')
                kind_expr = star_kind(b)
            else if (is_op(0, '(')) then
                p = p + 1
                if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                kind_expr = parse_expr()
                call expect_op(')')
            end if
        end function proc_type_name
    end function parse_declaration

    !> The type parameter values of TYPE(t(...)), after t: an N_ARGLIST of
    !> expressions, N_KWARG for keywords, and N_RANGE for "*" (ival = 1) and
    !> ":" (ival = 0).
    integer function parse_type_params() result(list)
        integer :: v, k
        list = new_node(N_ARGLIST, cur_line(), cur_col())
        p = p + 1
        do
            k = 0
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                k = new_node(N_KWARG, cur_line(), cur_col())
                nodes(k)%name = tx(0)
                p = p + 2
            end if
            if (is_op(0, '*') .or. is_op(0, ':')) then
                v = new_node(N_RANGE, cur_line(), cur_col())
                if (is_op(0, '*')) nodes(v)%ival = 1
                p = p + 1
            else
                v = parse_expr()
            end if
            if (k /= 0) then
                nodes(k)%a = v
                v = k
            end if
            call add_kid(list, v)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    end function parse_type_params

    !> After CHARACTER: *n, *(len), (len), (LEN=len), (len, KIND=k),
    !> (KIND=k, LEN=len); len may be * or :.
    subroutine parse_char_selector(kind_expr, len_expr, flags)
        integer, intent(out) :: kind_expr, len_expr, flags
        integer :: n
        kind_expr = 0
        len_expr = 0
        flags = 0
        if (is_op(0, '*')) then
            p = p + 1
            if (tk(0) == T_INT) then
                len_expr = parse_primary()
            else
                call expect_op('(')
                call length_value()
                call expect_op(')')
            end if
            return
        end if
        if (.not. is_op(0, '(')) return
        p = p + 1
        n = 0
        do
            n = n + 1
            if (is_word(0, 'kind') .and. is_op(1, '=')) then
                p = p + 2
                kind_expr = parse_expr()
            else if (is_word(0, 'len') .and. is_op(1, '=')) then
                p = p + 2
                call length_value()
            else if (n == 1) then
                call length_value()
            else
                kind_expr = parse_expr()
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    contains
        subroutine length_value()
            if (is_op(0, '*')) then
                flags = DECL_LEN_STAR
                p = p + 1
            else if (is_op(0, ':')) then
                flags = DECL_LEN_COLON
                call std_require(2003, 'a deferred length, len=:,', cur_line(), cur_col())
                p = p + 1
            else
                len_expr = parse_expr()
            end if
        end subroutine length_value
    end subroutine parse_char_selector

    !> [name:] SELECT CASE (expr), then CASE (values) [name] or CASE DEFAULT
    !> [name] blocks, then END SELECT [name].
    !> SELECT TYPE ([name =>] selector), then TYPE IS (t), CLASS IS (t) and
    !> CLASS DEFAULT blocks, then END SELECT.
    recursive integer function parse_select_type(cname, line, col) result(s)
        character(*), intent(in) :: cname
        integer, value :: line, col
        integer :: sel, g, stop_at, an, e
        p = p + 1
        s = new_node(N_SELECT_TYPE, line, col)
        nodes(s)%name = cname
        call expect_op('(')
        if (tk(0) == T_NAME .and. is_op(1, '=>')) then
            an = new_node(N_NAME, cur_line(), cur_col())
            nodes(an)%name = tx(0)
            nodes(s)%c = an
            p = p + 2
        end if
        sel = parse_expr()
        nodes(s)%a = sel
        call expect_op(')')
        call expect_eos()
        call skip_eos()
        stop_at = block_end()
        if (stop_at /= S_GUARD .and. stop_at /= S_END_SELECT) &
            call error_here('only TYPE IS, CLASS IS and CLASS DEFAULT can follow SELECT TYPE')
        do while (stop_at == S_GUARD)
            g = new_node(N_TYPE_GUARD, cur_line(), cur_col())
            select case (tx(0))
            case ('typeis')
                nodes(g)%op = 1
                p = p + 1
            case ('classis')
                nodes(g)%op = 2
                p = p + 1
            case ('classdefault')
                nodes(g)%op = 3
                p = p + 1
            case ('type')
                nodes(g)%op = 1
                p = p + 2
            case default
                if (is_word(1, 'default')) then
                    nodes(g)%op = 3
                else
                    nodes(g)%op = 2
                end if
                p = p + 2
            end select
            nodes(g)%name = ''
            if (nodes(g)%op /= 3) then
                call expect_op('(')
                if (tk(0) /= T_NAME) call error_here('expected a type name'//found())
                select case (tx(0))
                case ('integer', 'real', 'logical', 'character', 'complex', 'double', 'doubleprecision')
                    ! An intrinsic type: name = '$' and the keyword, a = its kind.
                    nodes(g)%name = '$'//tx(0)
                    if (tx(0) == 'double') then
                        p = p + 1
                        if (.not. is_word(0, 'precision')) call error_here('expected PRECISION')
                        nodes(g)%name = '$doubleprecision'
                    end if
                    p = p + 1
                    if (is_op(0, '(')) then
                        p = p + 1
                        if (nodes(g)%name == '$character') then
                            ! character(*) or character(len=*): any length.
                            do while (.not. is_op(0, ')'))
                                if (tk(0) == T_EOS) call error_here('expected )')
                                p = p + 1
                            end do
                        else
                            if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                            e = parse_expr()
                            nodes(g)%a = e
                        end if
                        call expect_op(')')
                    end if
                case default
                    nodes(g)%name = expect_name('a type name')
                end select
                call expect_op(')')
            end if
            if (tk(0) == T_NAME) then
                if (tx(0) /= cname) call error_here('this construct name does not match SELECT TYPE')
                p = p + 1
            end if
            call expect_eos()
            call add_kid(s, g)
            call parse_block(g, stop_at)
            if (stop_at /= S_GUARD .and. stop_at /= S_END_SELECT) call stray_end(stop_at, 'SELECT', line, col)
        end do
        if (is_word(0, 'endselect')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= cname) call error_here('END SELECT name "'//tx(0)//'" does not match the construct')
            p = p + 1
        else if (cname /= '') then
            call error_here('END SELECT for construct "'//cname//'" requires its name')
        end if
        call expect_eos()
    end function parse_select_type

    !> A SELECT CASE construct (SELECT TYPE and SELECT RANK go to their own
    !> procedures): the selector, then each CASE with its values and ranges and
    !> its block, up to END SELECT.
    integer function parse_select(cname) result(s)
        character(*), intent(in) :: cname
        integer :: line, col, sel, c, items, item, stop_at
        line = cur_line()
        col = cur_col()
        if (is_word(0, 'select')) then
            p = p + 1
            if (is_word(0, 'type')) then
                s = parse_select_type(cname, line, col)
                return
            end if
            if (is_word(0, 'rank')) then
                s = parse_select_rank(cname, line, col)
                return
            end if
            if (.not. is_word(0, 'case')) call error_here('expected CASE after SELECT'//found())
        end if
        p = p + 1
        call expect_op('(')
        sel = parse_expr()
        call expect_op(')')
        call expect_eos()
        s = new_node(N_SELECT, line, col)
        nodes(s)%name = cname
        nodes(s)%a = sel
        call skip_eos()
        stop_at = block_end()
        if (stop_at /= S_CASE .and. stop_at /= S_END_SELECT) &
            call error_here('only CASE statements can follow SELECT CASE')
        do while (stop_at == S_CASE)
            c = new_node(N_CASE, cur_line(), cur_col())
            p = p + 1
            if (is_word(0, 'default')) then
                p = p + 1
                nodes(c)%ival = 1
            else
                items = new_node(N_ARGLIST, cur_line(), cur_col())
                nodes(c)%a = items
                call expect_op('(')
                do
                    item = parse_subscript()
                    if (nodes(item)%kind == N_RANGE .and. nodes(item)%c /= 0) &
                        call error_here('a CASE range has the form lo:hi')
                    call add_kid(items, item)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
                call expect_op(')')
            end if
            call construct_name_check('CASE')
            call expect_eos()
            call add_kid(s, c)
            call parse_block(c, stop_at)
            if (stop_at /= S_CASE .and. stop_at /= S_END_SELECT) call stray_end(stop_at, 'SELECT', line, col)
        end do
        if (is_word(0, 'endselect')) then
            p = p + 1
        else
            p = p + 2
        end if
        call construct_name_check('END SELECT')
        call expect_eos()
    contains
        subroutine construct_name_check(what)
            character(*), intent(in) :: what
            if (tk(0) /= T_NAME) return
            if (cname == '') call error_here(what//' has a name, but its SELECT CASE has none')
            if (tx(0) /= cname) call error_here(what//' name "'//tx(0)//'" does not match "'//cname//'"')
            p = p + 1
        end subroutine construct_name_check
    end function parse_select

    !> SELECT RANK ([name =>] selector), then RANK (n), RANK (*) and RANK
    !> DEFAULT blocks, then END SELECT [name]. On entry the current token is
    !> RANK (after SELECT).
    recursive integer function parse_select_rank(cname, line, col) result(s)
        character(*), intent(in) :: cname
        integer, value :: line, col
        integer :: an, sel, c, r, stop_at
        p = p + 1
        s = new_node(N_SELECT_RANK, line, col)
        nodes(s)%name = cname
        call expect_op('(')
        if (tk(0) == T_NAME .and. is_op(1, '=>')) then
            an = new_node(N_NAME, cur_line(), cur_col())
            nodes(an)%name = tx(0)
            nodes(s)%c = an
            p = p + 2
        end if
        sel = parse_expr()
        nodes(s)%a = sel
        call expect_op(')')
        call expect_eos()
        rank_depth = rank_depth + 1
        call skip_eos()
        stop_at = block_end()
        if (stop_at /= S_RANK .and. stop_at /= S_END_SELECT) &
            call error_here('only RANK statements can follow SELECT RANK')
        do while (stop_at == S_RANK)
            c = new_node(N_CASE, cur_line(), cur_col())
            if (is_word(0, 'rankdefault')) then
                p = p + 1
                nodes(c)%ival = 1
            else if (is_word(1, 'default')) then
                p = p + 2
                nodes(c)%ival = 1
            else
                p = p + 1
                call expect_op('(')
                if (is_op(0, '*')) then
                    p = p + 1
                    nodes(c)%op = 1
                else
                    r = parse_expr()
                    nodes(c)%a = r
                end if
                call expect_op(')')
            end if
            if (tk(0) == T_NAME) then
                if (cname == '') call error_here('RANK has a name, but its SELECT RANK has none')
                if (tx(0) /= cname) call error_here('RANK name "'//tx(0)//'" does not match "'//cname//'"')
                p = p + 1
            end if
            call expect_eos()
            call add_kid(s, c)
            call parse_block(c, stop_at)
            if (stop_at /= S_RANK .and. stop_at /= S_END_SELECT) call stray_end(stop_at, 'SELECT', line, col)
        end do
        rank_depth = rank_depth - 1
        if (is_word(0, 'endselect')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (cname == '') call error_here('END SELECT has a name, but its SELECT RANK has none')
            if (tx(0) /= cname) call error_here('END SELECT name "'//tx(0)//'" does not match "'//cname//'"')
            p = p + 1
        else if (cname /= '') then
            call error_here('END SELECT for construct "'//cname//'" requires its name')
        end if
        call expect_eos()
    end function parse_select_rank

    !> WHERE (mask) assignment, or the construct WHERE (mask) ... [ELSEWHERE
    !> (mask) ...] [ELSEWHERE ...] END WHERE.
    integer function parse_where() result(s)
        integer :: line, col, mask, arm, stop_at, st
        line = cur_line()
        col = cur_col()
        p = p + 1
        call expect_op('(')
        mask = parse_expr()
        call expect_op(')')
        s = new_node(N_WHERE, line, col)
        arm = new_node(N_ARM, line, col)
        nodes(arm)%a = mask
        call add_kid(s, arm)
        if (tk(0) /= T_EOS) then
            st = parse_statement()
            if (nodes(st)%kind /= N_ASSIGN) call die(nodes(st)%line, nodes(st)%col, &
                                                     'a WHERE statement must contain an assignment', EXIT_SOURCE_ERROR)
            call add_kid(arm, st)
            return
        end if
        p = p + 1
        do
            call parse_block(arm, stop_at)
            select case (stop_at)
            case (S_END_WHERE)
                if (is_word(0, 'endwhere')) then
                    p = p + 1
                else
                    p = p + 2
                end if
                call expect_eos()
                exit
            case (S_ELSEWHERE)
                if (nodes(arm)%a == 0) call error_here('ELSEWHERE after a plain ELSEWHERE')
                if (is_word(0, 'elsewhere')) then
                    p = p + 1
                else
                    p = p + 2
                end if
                arm = new_node(N_ARM, cur_line(), cur_col())
                if (is_op(0, '(')) then
                    p = p + 1
                    mask = parse_expr()
                    nodes(arm)%a = mask
                    call expect_op(')')
                end if
                call expect_eos()
                call add_kid(s, arm)
            case default
                call stray_end(stop_at, 'WHERE', line, col)
            end select
        end do
    end function parse_where

    !> An IF statement: an IF construct (IF ... THEN, ELSE IF, ELSE, END IF),
    !> a logical IF with one action statement, or an arithmetic IF (three
    !> labels). cname is the construct name, or ''.
    recursive integer function parse_if(cname) result(s)
        character(*), intent(in) :: cname
        integer :: cond, arm, line, col, stop_at, action
        line = cur_line()
        col = cur_col()
        p = p + 1
        call expect_op('(')
        cond = parse_expr()
        call expect_op(')')
        if (cname /= '' .and. .not. (is_word(0, 'then') .and. tk(1) == T_EOS)) &
            call error_here('only an IF construct (IF (...) THEN) can have a construct name')
        if (tk(0) == T_INT) then
            ! Arithmetic IF: IF (e) negative, zero, positive.
            call std_deleted(2018, 'the arithmetic IF', line, col)
            call std_obsolescent(1990, 'the arithmetic IF', line, col)
            s = new_node(N_ARITH_IF, line, col)
            nodes(s)%a = cond
            do arm = 1, 3
                action = new_node(N_INT, cur_line(), cur_col())
                nodes(action)%ival = label_value()
                call add_kid(s, action)
                if (arm < 3) call expect_op(',')
            end do
            call expect_eos()
            return
        end if
        s = new_node(N_IF, line, col)
        nodes(s)%name = cname
        arm = new_node(N_ARM, line, col)
        nodes(arm)%a = cond
        call add_kid(s, arm)
        if (.not. is_word(0, 'then') .or. tk(1) /= T_EOS) then
            ! Logical IF: one action statement.
            if (tk(0) /= T_NAME) call error_here('expected a statement after IF (...)'//found())
            ! (An arithmetic IF may follow, IF (A) IF (B) 10, 20, 30, as in
            ! FORTRAN 77, which forbids only a DO, a block IF, END and
            ! another logical IF.)
            if (is_word(0, 'if') .and. is_op(1, '(')) then
                if (tk(after_parens(1)) == T_INT) then
                    action = parse_statement()
                    call add_kid(arm, action)
                    nodes(s)%ival = 1
                    return
                end if
            end if
            if (.not. is_op(1, '=')) then
                select case (tx(0))
                case ('if', 'do', 'end', 'enddo', 'endif', 'else', 'elseif', 'program', 'endprogram', &
                      'integer', 'real', 'logical', 'double', 'doubleprecision', 'implicit', 'complex', &
                      'doublecomplex')
                    call error_here('this statement cannot follow a logical IF')
                end select
            end if
            action = parse_statement()
            call add_kid(arm, action)
            nodes(s)%ival = 1
            return
        end if
        p = p + 1
        call expect_eos()
        do
            call parse_block(arm, stop_at)
            select case (stop_at)
            case (S_END_IF)
                if (is_word(0, 'endif')) then
                    p = p + 1
                else
                    p = p + 2
                end if
                call construct_name_after('END IF', .true.)
                call expect_eos()
                exit
            case (S_ELSE_IF)
                if (nodes(arm)%a == 0) call error_here('ELSE IF after ELSE')
                if (is_word(0, 'elseif')) then
                    p = p + 1
                else
                    p = p + 2
                end if
                arm = new_node(N_ARM, cur_line(), cur_col())
                call expect_op('(')
                cond = parse_expr()
                nodes(arm)%a = cond
                call expect_op(')')
                if (.not. is_word(0, 'then')) call error_here('expected THEN'//found())
                p = p + 1
                call construct_name_after('ELSE IF', .false.)
                call expect_eos()
                call add_kid(s, arm)
            case (S_ELSE)
                if (nodes(arm)%a == 0) call error_here('a second ELSE in one IF construct')
                p = p + 1
                call construct_name_after('ELSE', .false.)
                call expect_eos()
                arm = new_node(N_ARM, cur_line(), cur_col())
                call add_kid(s, arm)
            case (S_END_PROGRAM)
                call stray_end(stop_at, 'IF', line, col)
            case default
                call stray_end(stop_at)
            end select
        end do
    contains
        !> The optional construct name after ELSE, ELSE IF ... THEN or END IF,
        !> which must be the IF construct's; END IF of a named IF needs it.
        subroutine construct_name_after(what, required)
            character(*), intent(in) :: what
            logical, intent(in) :: required
            if (tk(0) == T_NAME) then
                if (cname == '') call error_here(what//' has a name, but its IF construct has none')
                if (tx(0) /= cname) call error_here(what//' name "'//tx(0)//'" does not match "'//cname//'"')
                p = p + 1
            else if (required .and. cname /= '') then
                call error_here(what//' for construct "'//cname//'" requires its name')
            end if
        end subroutine construct_name_after
    end function parse_if

    !> FORALL (i = lo:hi[:stride], ... [, mask]) assignment, or the construct
    !> of that header, statements and END FORALL [name].
    recursive integer function parse_forall(cname) result(s)
        character(*), intent(in) :: cname
        integer :: line, col, stop_at, st
        line = cur_line()
        col = cur_col()
        s = new_node(N_FORALL, line, col)
        nodes(s)%name = cname
        p = p + 1
        call parse_concurrent_header(s, 'FORALL')
        if (tk(0) /= T_EOS) then
            ! The FORALL statement: one assignment.
            if (cname /= '') call error_here('only a FORALL construct can have a name')
            st = parse_statement()
            if (nodes(st)%kind /= N_ASSIGN .and. nodes(st)%kind /= N_PTR_ASSIGN) &
                call die(nodes(st)%line, nodes(st)%col, 'a FORALL statement must be followed by an assignment', &
                         EXIT_SOURCE_ERROR)
            call add_kid(s, st)
            return
        end if
        p = p + 1
        call parse_block(s, stop_at)
        if (stop_at /= S_END_FORALL) call stray_end(stop_at)
        if (is_word(0, 'endforall')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (cname == '') call error_here('END FORALL has a name, but its FORALL has none')
            if (tx(0) /= cname) call error_here('END FORALL name "'//tx(0)//'" does not match "'//cname//'"')
            p = p + 1
        else if (cname /= '') then
            call error_here('END FORALL for construct "'//cname//'" requires its name')
        end if
        call expect_eos()
    end function parse_forall

    !> The header of FORALL or DO CONCURRENT: ([integer [(kind)] ::] i = lo:hi
    !> [:stride], ... [, mask]), into a and b of s.
    subroutine parse_concurrent_header(s, what)
        integer, value :: s
        character(*), intent(in) :: what
        integer :: h, sp, e
        call expect_op('(')
        h = new_node(N_FORALL_SPEC, cur_line(), cur_col())
        nodes(s)%a = h
        if (is_word(0, 'integer') .and. (is_op(1, '::') .or. is_op(1, '('))) then
            nodes(h)%ival = 1
            p = p + 1
            if (is_op(0, '(')) then
                p = p + 1
                if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                e = parse_expr()
                nodes(h)%b = e
                call expect_op(')')
            end if
            call expect_op('::')
        else if (is_op(1, '::')) then
            call error_here('the type in a '//what//' header must be INTEGER'//found())
        end if
        do
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                sp = new_node(N_FORALL_SPEC, cur_line(), cur_col())
                nodes(sp)%name = tx(0)
                p = p + 2
                e = parse_expr()
                nodes(sp)%a = e
                call expect_op(':')
                e = parse_expr()
                nodes(sp)%b = e
                if (is_op(0, ':')) then
                    p = p + 1
                    e = parse_expr()
                    nodes(sp)%c = e
                end if
                call add_kid(h, sp)
            else
                if (nkids(h) == 0) call error_here('expected an index, as in '//what//' (i = 1:n)'//found())
                e = parse_expr()
                nodes(s)%b = e
                exit
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    end subroutine parse_concurrent_header

    !> The locality specifiers after the header of DO CONCURRENT (F2018, and
    !> REDUCE F2023): LOCAL (list), LOCAL_INIT (list), SHARED (list),
    !> DEFAULT (NONE) and REDUCE (op : list), in any order.
    integer function parse_locality() result(loc)
        integer :: which, op, item
        character(:), allocatable :: word
        loc = 0
        do while (tk(0) == T_NAME .and. is_op(1, '('))
            if (loc == 0) loc = new_node(N_LOCALITY, cur_line(), cur_col())
            word = tx(0)
            if (word == 'reduce') then
                call std_require(2023, 'the REDUCE locality', cur_line(), cur_col())
            else
                call std_require(2018, 'locality specifiers (LOCAL, SHARED, DEFAULT(NONE))', cur_line(), cur_col())
            end if
            p = p + 2
            op = 0
            select case (word)
            case ('local'); which = LOC_LOCAL
            case ('local_init'); which = LOC_LOCAL_INIT
            case ('shared'); which = LOC_SHARED
            case ('default')
                if (.not. is_word(0, 'none')) call error_here('expected DEFAULT (NONE)'//found())
                if (nodes(loc)%ival == 1) call error_here('DEFAULT (NONE) is given twice')
                nodes(loc)%ival = 1
                p = p + 1
                call expect_op(')')
                cycle
            case ('reduce')
                which = LOC_REDUCE
                if (tk(0) == T_OP) then
                    select case (tx(0))
                    case ('+'); op = OP_ADD
                    case ('*'); op = OP_MUL
                    case ('.and.'); op = OP_AND
                    case ('.or.'); op = OP_OR
                    case ('.eqv.'); op = OP_EQV
                    case ('.neqv.'); op = OP_NEQV
                    end select
                else if (tk(0) == T_NAME) then
                    select case (tx(0))
                    case ('max'); op = RED_MAX
                    case ('min'); op = RED_MIN
                    case ('iand'); op = RED_IAND
                    case ('ior'); op = RED_IOR
                    case ('ieor'); op = RED_IEOR
                    end select
                end if
                if (op == 0) call error_here('expected a REDUCE operation: +, *, .AND., .OR., .EQV., .NEQV., '// &
                                             'MAX, MIN, IAND, IOR or IEOR'//found())
                p = p + 1
                call expect_op(':')
            case default
                call error_here('expected LOCAL, LOCAL_INIT, SHARED, DEFAULT or REDUCE after the DO CONCURRENT '// &
                                'header, not "'//word//'"')
            end select
            do
                item = new_node(N_NAME, cur_line(), cur_col())
                nodes(item)%name = expect_name('a variable')
                nodes(item)%ival = which
                nodes(item)%op = op
                call add_kid(loc, item)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
        end do
    end function parse_locality

    !> A DO construct: a counted DO (with an optional terminating label, as in
    !> DO 10 I = 1, N), DO WHILE, a plain DO, or DO CONCURRENT, with its block.
    recursive integer function parse_do(cname) result(s)
        character(*), intent(in) :: cname
        integer :: line, col, var, e, stop_at, target, ios
        line = cur_line()
        col = cur_col()
        p = p + 1
        target = 0
        if (tk(0) == T_INT) then
            call text_int(tx(0), target, ios)
            p = p + 1
        end if
        if (is_op(0, ',')) p = p + 1
        if (tk(0) == T_EOS) then
            s = new_node(N_DO_FOREVER, line, col)
        else if (is_word(0, 'while') .and. is_op(1, '(')) then
            p = p + 2
            s = new_node(N_DO_WHILE, line, col)
            e = parse_expr()
            nodes(s)%a = e
            call expect_op(')')
        else if (is_word(0, 'concurrent') .and. is_op(1, '(')) then
            s = new_node(N_DO_CONCURRENT, line, col)
            p = p + 1
            call parse_concurrent_header(s, 'DO CONCURRENT')
            call set_c(s, parse_locality())
        else
            s = new_node(N_DO, line, col)
            var = new_node(N_NAME, cur_line(), cur_col())
            nodes(var)%name = expect_name('a DO variable')
            nodes(s)%a = var
            call expect_op('=')
            e = parse_expr()
            nodes(s)%b = e
            call expect_op(',')
            e = parse_expr()
            nodes(s)%c = e
            if (is_op(0, ',')) then
                p = p + 1
                e = parse_expr()
                nodes(s)%d = e
            end if
        end if
        nodes(s)%name = cname
        call expect_eos()
        if (target /= 0) then
            call parse_labeled_body(s, target, line, col)
            return
        end if
        call parse_block(s, stop_at)
        if (stop_at == S_END_PROGRAM) call stray_end(stop_at, 'DO', line, col)
        if (stop_at /= S_END_DO) call stray_end(stop_at)
        if (is_word(0, 'enddo')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= cname) call error_here('END DO name "'//tx(0)//'" does not match the DO construct')
            p = p + 1
        else if (cname /= '') then
            call error_here('END DO for construct "'//cname//'" requires its name')
        end if
        call expect_eos()
    end function parse_do

    integer function parse_print() result(s)
        integer :: line, col
        line = cur_line()
        col = cur_col()
        p = p + 1
        s = new_node(N_PRINT, line, col)
        call parse_format_spec(s)
        if (tk(0) == T_EOS) then
            p = p + 1
            return
        end if
        call expect_op(',')
        call parse_items(s)
    end function parse_print

    !> The format of PRINT or WRITE: "*" for list-directed output, or a
    !> character literal.
    subroutine parse_format_spec(s)
        integer, value :: s
        integer :: f, line, col
        if (is_op(0, '*')) then
            p = p + 1
        else if (tk(0) == T_STR .and. (is_op(1, ',') .or. is_op(1, ')') .or. tk(1) == T_EOS)) then
            f = new_node(N_STR, cur_line(), cur_col())
            nodes(f)%name = tx(0)
            nodes(s)%a = f
            p = p + 1
        else if (tk(0) == T_INT .and. (is_op(1, ',') .or. is_op(1, ')') .or. tk(1) == T_EOS)) then
            ! The label of a FORMAT statement, resolved when the unit ends.
            line = cur_line()
            col = cur_col()
            f = new_node(N_STR, line, col)
            nodes(f)%name = ''
            nodes(s)%a = f
            call add_format(fmt_refs, nfmt_refs, label_value(), f, '', line, col)
        else
            ! A format given by a CHARACTER expression, evaluated at run time.
            f = parse_expr()
            nodes(s)%a = f
        end if
    end subroutine parse_format_spec

    !> READ fmt [, items] or READ (control list) [items]. The control list is
    !> a unit, then a format, by position or keyword, and IOSTAT=.
    integer function parse_read() result(s)
        integer :: line, col, npos, u, v
        logical :: have_fmt
        have_fmt = .false.
        line = cur_line()
        col = cur_col()
        p = p + 1
        s = new_node(N_READ, line, col)
        if (.not. is_op(0, '(')) then
            call parse_format_spec(s)
            if (tk(0) == T_EOS) then
                p = p + 1
                return
            end if
            call expect_op(',')
            call parse_items(s)
            return
        end if
        p = p + 1
        npos = 0
        do
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                call std_io_spec(tx(0))
                select case (tx(0))
                case ('unit')
                    p = p + 2
                    call parse_unit()
                case ('fmt')
                    p = p + 2
                    call parse_format_spec(s)
                    have_fmt = .true.
                case ('nml')
                    ! NML=group: the group as the format (ival = 1).
                    if (have_fmt) call error_here('a namelist READ or WRITE cannot have a format')
                    p = p + 2
                    call set_a(s, new_node(N_NAME, cur_line(), cur_col()))
                    nodes(nodes(s)%a)%name = expect_name('a namelist group name')
                    nodes(nodes(s)%a)%ival = 1
                    have_fmt = .true.
                case ('iostat')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%c = v
                case ('advance')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%d = v
                case ('size')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%ival = v
                case ('iomsg')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%op = v
                case ('end', 'err', 'eor')
                    call add_branch(s)
                case ('decimal', 'round', 'blank', 'pad', 'pos')
                    call add_mode(s)
                case ('sign', 'delim', 'leading_zero')
                    call error_here(upper_kw(tx(0))//'= is only for output, not READ')
                case default
                    call error_here(upper_kw(tx(0))//'= is not supported yet in READ')
                end select
            else
                npos = npos + 1
                if (npos == 1) then
                    call parse_unit()
                else if (npos == 2) then
                    call parse_format_spec(s)
                    have_fmt = .true.
                else
                    call error_here('unexpected item in the READ control list'//found())
                end if
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        ! Without a format: an unformatted READ.
        if (.not. have_fmt) nodes(s)%name = 'unformatted'
        if (have_fmt) nodes(s)%name = 'parens'
        call expect_op(')')
        if (tk(0) == T_EOS) then
            p = p + 1
            return
        end if
        call parse_items(s)
    contains
        subroutine parse_unit()
            if (is_op(0, '*')) then
                p = p + 1
            else
                u = parse_expr()
                nodes(s)%b = u
            end if
        end subroutine parse_unit
    end function parse_read

    !> WRITE (control list) [items]: a unit (*, a unit number or a CHARACTER
    !> variable for an internal WRITE) and a format, by position or keyword,
    !> then IOSTAT= and ADVANCE=.
    integer function parse_write() result(s)
        integer :: line, col, u, npos, v
        logical :: have_unit, have_fmt
        line = cur_line()
        col = cur_col()
        p = p + 1
        call expect_op('(')
        s = new_node(N_PRINT, line, col)
        npos = 0
        have_unit = .false.
        have_fmt = .false.
        do
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                call std_io_spec(tx(0))
                select case (tx(0))
                case ('unit')
                    p = p + 2
                    call parse_wunit()
                case ('fmt')
                    p = p + 2
                    call parse_format_spec(s)
                    have_fmt = .true.
                case ('nml')
                    ! NML=group: the group as the format (ival = 1).
                    if (have_fmt) call error_here('a namelist READ or WRITE cannot have a format')
                    p = p + 2
                    call set_a(s, new_node(N_NAME, cur_line(), cur_col()))
                    nodes(nodes(s)%a)%name = expect_name('a namelist group name')
                    nodes(nodes(s)%a)%ival = 1
                    have_fmt = .true.
                case ('iostat')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%c = v
                case ('advance')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%d = v
                case ('iomsg')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%op = v
                case ('err')
                    call add_branch(s)
                case ('decimal', 'sign', 'round', 'delim', 'leading_zero', 'pos')
                    call add_mode(s)
                case ('blank', 'pad', 'size', 'eor', 'end')
                    call error_here(upper_kw(tx(0))//'= is only for input, not WRITE')
                case default
                    call error_here(upper_kw(tx(0))//'= is not supported yet in WRITE')
                end select
            else
                npos = npos + 1
                if (npos == 1) then
                    call parse_wunit()
                else if (npos == 2) then
                    call parse_format_spec(s)
                    have_fmt = .true.
                else
                    call error_here('unexpected item in the WRITE control list'//found())
                end if
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        if (.not. have_unit) call error_here('WRITE needs a unit, as in write (*, *)')
        ! Without a format: an unformatted WRITE.
        if (.not. have_fmt) nodes(s)%name = 'unformatted'
        if (have_fmt) nodes(s)%name = 'parens'
        call expect_op(')')
        if (tk(0) == T_EOS) then
            p = p + 1
            return
        end if
        call parse_items(s)
    contains
        subroutine parse_wunit()
            have_unit = .true.
            if (is_op(0, '*')) then
                p = p + 1
            else
                ! A unit number, or a CHARACTER variable for an internal WRITE.
                u = parse_expr()
                nodes(s)%b = u
            end if
        end subroutine parse_wunit
    end function parse_write

    !> OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE or FLUSH: a list of
    !> specifiers in parentheses, the first of which may be the unit without
    !> UNIT=; the last four also take a bare unit, as in "rewind 10".
    integer function parse_io_control(kw) result(s)
        character(*), intent(in) :: kw
        integer :: line, col, e, k, npos
        line = cur_line()
        col = cur_col()
        p = p + 1
        s = new_node(N_IOCTL, line, col)
        nodes(s)%name = kw
        if (.not. is_op(0, '(')) then
            if (kw == 'open' .or. kw == 'close' .or. kw == 'inquire') &
                call error_here('expected "(" after '//upper_kw(kw))
            if (tk(0) == T_EOS) call error_here(upper_kw(kw)//' needs a unit')
            call add_spec('unit')
            call expect_eos()
            return
        end if
        p = p + 1
        npos = 0
        do
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                call std_io_spec(tx(0))
                p = p + 2
                call add_spec(tx(-2))
            else
                npos = npos + 1
                if (npos > 1) call error_here('expected a specifier such as FILE='//found())
                call add_spec('unit')
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
        call expect_eos()
    contains
        subroutine add_spec(name)
            character(*), intent(in) :: name
            k = new_node(N_KWARG, cur_line(), cur_col())
            nodes(k)%name = name
            e = parse_expr()
            nodes(k)%a = e
            call add_kid(s, k)
        end subroutine add_spec
    end function parse_io_control

    subroutine parse_items(s)
        integer, value :: s
        integer :: e
        do
            e = parse_expr()
            call add_kid(s, e)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
    end subroutine parse_items

    integer function parse_stop(line, col, is_error) result(s)
        integer, value :: line, col
        logical, intent(in) :: is_error
        integer :: e
        s = new_node(N_STOP, line, col)
        if (is_error) nodes(s)%ival = 1
        if (tk(0) /= T_EOS .and. .not. is_op(0, ',')) then
            e = parse_expr()
            nodes(s)%a = e
        end if
        ! [, QUIET = logical] (F2018)
        if (is_op(0, ',')) then
            call std_require(2018, 'QUIET=', cur_line(), cur_col())
            p = p + 1
            if (expect_name('QUIET=') /= 'quiet') call error_here('expected QUIET= after the STOP code')
            call expect_op('=')
            e = parse_expr()
            nodes(s)%b = e
        end if
        call expect_eos()
    end function parse_stop

    ! ---------------------------------------------------------------- expressions
    !> Precedence, lowest first: .eqv./.neqv., .or., .and., .not., relational,
    !> //, binary + -, * /, **.  Unary +/- applies to a whole term at the start
    !> of an expression and, as a GNU extension, after another operator.
    recursive integer function parse_expr() result(e)
        integer :: rhs, l, c
        character(:), allocatable :: nm
        ! A defined binary operator .name. has the lowest precedence.
        e = parse_eqv()
        do while (is_defined_op(0))
            nm = tx(0)
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_eqv()
            e = binary(OP_DEFINED, e, rhs, l, c)
            nodes(e)%name = nm
        end do
    end function parse_expr

    !> A .name. operator that is not intrinsic.
    logical function is_defined_op(k)
        integer, value :: k
        character(:), allocatable :: t
        is_defined_op = .false.
        if (tk(k) /= T_OP) return
        t = tx(k)
        if (len(t) < 3) return
        if (t(1:1) /= '.' .or. t(len(t):len(t)) /= '.') return
        select case (t)
        case ('.and.', '.or.', '.not.', '.eqv.', '.neqv.', '.nil.')
            return
        end select
        is_defined_op = .true.
    end function is_defined_op

    recursive integer function parse_eqv() result(e)
        integer :: rhs, l, c, op
        e = parse_or()
        do
            if (is_op(0, '.eqv.')) then
                op = OP_EQV
            else if (is_op(0, '.neqv.')) then
                op = OP_NEQV
            else
                exit
            end if
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_or()
            e = binary(op, e, rhs, l, c)
        end do
    end function parse_eqv

    recursive integer function parse_or() result(e)
        integer :: rhs, l, c
        e = parse_and()
        do while (is_op(0, '.or.'))
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_and()
            e = binary(OP_OR, e, rhs, l, c)
        end do
    end function parse_or

    recursive integer function parse_and() result(e)
        integer :: rhs, l, c
        e = parse_not()
        do while (is_op(0, '.and.'))
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_not()
            e = binary(OP_AND, e, rhs, l, c)
        end do
    end function parse_and

    recursive integer function parse_not() result(e)
        integer :: operand, l, c
        if (is_op(0, '.not.')) then
            l = cur_line(); c = cur_col()
            p = p + 1
            operand = parse_not()
            e = unary(OP_NOT, operand, l, c)
        else
            e = parse_rel()
        end if
    end function parse_not

    recursive integer function parse_rel() result(e)
        integer :: rhs, op, l, c
        e = parse_concat()
        op = 0
        if (tk(0) == T_OP) then
            select case (tx(0))
            case ('=='); op = OP_EQ
            case ('/='); op = OP_NE
            case ('<'); op = OP_LT
            case ('<='); op = OP_LE
            case ('>'); op = OP_GT
            case ('>='); op = OP_GE
            end select
        end if
        if (op == 0) return
        l = cur_line(); c = cur_col()
        p = p + 1
        rhs = parse_concat()
        e = binary(op, e, rhs, l, c)
        if (tk(0) == T_OP) then
            select case (tx(0))
            case ('==', '/=', '<', '<=', '>', '>=')
                call error_here('relational operators cannot be chained; use parentheses')
            end select
        end if
    end function parse_rel

    recursive integer function parse_concat() result(e)
        integer :: rhs, l, c
        e = parse_add()
        do while (is_op(0, '//'))
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_add()
            e = binary(OP_CONCAT, e, rhs, l, c)
        end do
    end function parse_concat

    recursive integer function parse_add() result(e)
        integer :: rhs, op, l, c
        if (is_op(0, '-') .or. is_op(0, '+')) then
            l = cur_line(); c = cur_col()
            if (is_op(0, '-')) then
                op = OP_NEG
            else
                op = OP_PLUS
            end if
            p = p + 1
            rhs = parse_mul()
            e = unary(op, rhs, l, c)
        else
            e = parse_mul()
        end if
        do
            if (is_op(0, '+')) then
                op = OP_ADD
            else if (is_op(0, '-')) then
                op = OP_SUB
            else
                exit
            end if
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_mul()
            e = binary(op, e, rhs, l, c)
        end do
    end function parse_add

    recursive integer function parse_mul() result(e)
        integer :: rhs, op, l, c
        e = parse_power()
        do
            if (is_op(0, '*')) then
                op = OP_MUL
            else if (is_op(0, '/')) then
                if (slash_depth > 0 .and. is_op(1, ')')) exit
                op = OP_DIV
            else
                exit
            end if
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_power()
            e = binary(op, e, rhs, l, c)
        end do
    end function parse_mul

    recursive integer function parse_power() result(e)
        integer :: rhs, l, c
        e = parse_operand()
        if (is_op(0, '**')) then
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_power()
            e = binary(OP_POW, e, rhs, l, c)
        end if
    end function parse_power

    recursive integer function parse_operand() result(e)
        integer :: operand, op, l, c
        if (is_op(0, '-') .or. is_op(0, '+')) then
            l = cur_line(); c = cur_col()
            if (is_op(0, '-')) then
                op = OP_NEG
            else
                op = OP_PLUS
            end if
            p = p + 1
            operand = parse_power()
            e = unary(op, operand, l, c)
        else
            e = parse_primary()
        end if
    end function parse_operand

    !> A primary of an expression: a literal, a name with its subscripts or
    !> arguments and components, a substring, a parenthesized expression (a
    !> value, not the variable), a COMPLEX literal, an array constructor, an
    !> implied DO, a conditional expression (F2023), or a defined unary
    !> operation.
    recursive integer function parse_primary() result(e)
        integer :: l, c, sub, r, kn
        integer :: k_operand
        integer :: save_p, re, im
        l = cur_line(); c = cur_col()
        if (is_op(0, '.nil.')) then
            ! .NIL. (F2023): an absent argument, in a conditional argument.
            e = new_node(N_NAME, l, c)
            nodes(e)%name = '$nil'
            p = p + 1
            return
        end if
        if (is_defined_op(0)) then
            ! A defined unary operator has the highest precedence.
            e = new_node(N_UNARY, cur_line(), cur_col())
            nodes(e)%op = OP_DEFINED
            nodes(e)%name = tx(0)
            p = p + 1
            k_operand = parse_primary()
            nodes(e)%a = k_operand
            return
        end if
        select case (tk(0))
        case (T_INT)
            e = new_node(N_INT, l, c)
            nodes(e)%name = tx(0)
            p = p + 1
        case (T_REAL)
            e = new_node(N_REAL, l, c)
            nodes(e)%name = tx(0)
            block
                integer :: q
                character(:), allocatable :: lit
                lit = tx(0)
                q = scan(lit, 'q_')
                if (q > 0) then
                    if (lit(q:q) == 'q') then
                        ! (GNU's exponent letter Q, 1.0q0: REAL(16).)
                        call std_extension('the exponent letter Q, as in 1.0Q0,', l, c)
                        lit = lit(:q - 1)//'e'//lit(q + 1:)//'_16'
                        nodes(e)%name = lit
                    end if
                end if
            end block
            p = p + 1
        case (T_BOZ)
            if (.not. in_data_values) call std_require(2003, 'a BOZ constant outside DATA', l, c)
            e = new_node(N_BOZ, l, c)
            nodes(e)%name = tx(0)
            p = p + 1
        case (T_LOGIC)
            e = new_node(N_LOGIC, l, c)
            block
                character(:), allocatable :: w
                w = tx(0)
                if (w(1:1) == 't') nodes(e)%ival = 1
                ! (Its kind: name = "1" of .true._1.)
                if (index(w, '_') > 0) nodes(e)%name = w(index(w, '_') + 1:)
            end block
            p = p + 1
        case (T_STR, T_CKIND)
            kn = 0
            if (tk(0) == T_CKIND) then
                ! The kind of kind_'text': 1 or a named constant.
                if (verify(tx(0), '0123456789') == 0) then
                    kn = new_node(N_INT, l, c)
                else
                    kn = new_node(N_NAME, l, c)
                end if
                nodes(kn)%name = tx(0)
                p = p + 1
            end if
            e = new_node(N_STR, l, c)
            nodes(e)%name = tx(0)
            nodes(e)%b = kn
            p = p + 1
            if (tk(0) == T_OP .and. is_op(0, '(')) then
                ! A substring of a constant, as in "0123456789"(d:d).
                sub = new_node(N_SUBSTR, cur_line(), cur_col())
                nodes(sub)%a = e
                p = p + 1
                r = parse_subscript()
                if (nodes(r)%kind /= N_RANGE) call error_here('expected a substring range, as in (i:j)')
                nodes(sub)%b = r
                call expect_op(')')
                e = sub
            end if
        case (T_NAME)
            if (is_op(1, '(')) then
                e = new_node(N_CALL, l, c)
                nodes(e)%name = tx(0)
                p = p + 2
                call parse_args(e)
                if (is_op(0, '(') .and. .not. substring_ahead()) then
                    ! t(type parameters)(components): a structure constructor
                    ! of a parameterized derived type (d = the parameters).
                    r = new_node(N_ARGLIST, l, c)
                    nodes(r)%kids = nodes(e)%kids
                    nodes(r)%nk = nodes(e)%nk
                    nodes(e)%nk = 0
                    nodes(e)%d = r
                    p = p + 1
                    call parse_args(e)
                end if
                if (is_op(0, '[')) e = parse_image_selector(e)
                call parse_components(e)
                if (is_op(0, '(')) then
                    ! A substring of an array element, as in names(i)(1:3).
                    sub = new_node(N_SUBSTR, cur_line(), cur_col())
                    nodes(sub)%a = e
                    p = p + 1
                    r = parse_subscript()
                    if (nodes(r)%kind /= N_RANGE) call error_here('expected a substring range, as in (i:j)')
                    nodes(sub)%b = r
                    call expect_op(')')
                    e = sub
                end if
            else
                e = new_node(N_NAME, l, c)
                nodes(e)%name = tx(0)
                p = p + 1
                if (is_op(0, '[')) e = parse_image_selector(e)
                call parse_components(e)
            end if
        case default
            if (is_op(0, '(') .and. is_op(1, '/')) then
                p = p + 2
                slash_depth = slash_depth + 1
                e = parse_constructor(l, c, '/')
                slash_depth = slash_depth - 1
                call part_of_value('(/ ... /)')
            else if (is_op(0, '(')) then
                p = p + 1
                e = parse_expr()
                if (is_op(0, '?')) then
                    ! A conditional expression (F2023): (c ? e : c ? e : e).
                    e = parse_conditional(e, l, c)
                    return
                end if
                if (is_op(0, ',')) then
                    ! (re, im) is a COMPLEX literal; otherwise an implied DO.
                    save_p = p
                    p = p + 1
                    im = 0
                    if (.not. (tk(0) == T_NAME .and. is_op(1, '='))) then
                        im = parse_expr()
                        if (.not. is_op(0, ')')) im = 0
                    end if
                    if (im /= 0) then
                        p = p + 1
                        re = e
                        e = new_node(N_CPLX, l, c)
                        nodes(e)%a = re
                        nodes(e)%b = im
                    else
                        p = save_p
                        e = parse_implied_do(e, l, c)
                    end if
                else
                    call expect_op(')')
                    call part_of_value('(a + b)')
                    ! A variable in parentheses is a value, not the variable:
                    ! (x) passed as an argument is a copy.
                    select case (nodes(e)%kind)
                    case (N_NAME, N_CALL, N_COMPONENT, N_SUBSTR)
                        re = e
                        e = new_node(N_UNARY, l, c)
                        nodes(e)%op = OP_PLUS
                        nodes(e)%a = re
                        nodes(e)%ival = 1
                    end select
                end if
            else if (is_op(0, '[')) then
                call std_require(2003, 'an array constructor in [ ]', l, c)
                p = p + 1
                e = parse_constructor(l, c, ']')
                call part_of_value('[ ... ]')
            else
                call error_here('expected an expression'//found())
            end if
        end select
    contains
        !> A component, subscript or substring of a value that is not a
        !> variable, such as (a + b)%x or [1, 2, 3](2), is not Fortran (an
        !> analogue of Python's (a + b).x): the value must be named first.
        subroutine part_of_value(what)
            character(*), intent(in) :: what
            if (is_op(0, '%')) then
                call error_here('a component of an expression, as in '//what//'%x, is not Fortran;'// &
                                ' name the value first: associate (t => ...) ... t%x ... end associate')
            else if (is_op(0, '(')) then
                call error_here('a subscript or substring of an expression, as in '//what//'(2), is not'// &
                                ' Fortran; name the value first: associate (t => ...) ... t(2) ... end associate')
            end if
        end subroutine part_of_value
    end function parse_primary

    !> Whether the parentheses starting here hold a substring range (a ":" at
    !> their own level), as in a(i)(2:3), rather than the components of a
    !> structure constructor, as in t(8, 2)(x, y).
    logical function substring_ahead() result(yes)
        integer :: j, depth
        yes = .false.
        depth = 0
        j = 0
        do
            if (tk(j) == T_EOS .or. tk(j) == T_EOF) return
            if (is_op(j, '(') .or. is_op(j, '[')) then
                depth = depth + 1
            else if (is_op(j, ')') .or. is_op(j, ']')) then
                depth = depth - 1
                if (depth == 0) return
            else if (depth == 1 .and. (is_op(j, ':') .or. is_op(j, '::'))) then
                yes = .true.
                return
            end if
            j = j + 1
        end do
    end function substring_ahead

    !> The rest of a conditional expression, after "(" and its first condition
    !> cond: "? e1 [: c2 ? e2] ... : e )".
    recursive integer function parse_conditional(cond, l, c) result(e)
        integer, value :: cond, l, c
        integer :: x
        call std_require(2023, 'a conditional expression', l, c)
        e = new_node(N_COND, l, c)
        call add_kid(e, cond)
        do
            call expect_op('?')
            x = parse_expr()
            call add_kid(e, x)
            call expect_op(':')
            x = parse_expr()
            call add_kid(e, x)
            if (.not. is_op(0, '?')) exit
        end do
        call expect_op(')')
    end function parse_conditional

    !> Component selectors after a designator: %name or %name(subscripts),
    !> any number of times; e becomes the last N_COMPONENT.
    recursive subroutine parse_components(e)
        integer, intent(inout) :: e
        integer :: cpt, sub, r
        do while (is_op(0, '%'))
            p = p + 1
            cpt = new_node(N_COMPONENT, cur_line(), cur_col())
            nodes(cpt)%name = expect_name('a component name')
            nodes(cpt)%a = e
            if (is_op(0, '(')) then
                p = p + 1
                call parse_args(cpt)
                ! An empty argument list: a call, as of a procedure pointer.
                if (nkids(cpt) == 0) nodes(cpt)%ival = -6
            end if
            e = cpt
            if (is_op(0, '(')) then
                ! A substring of a CHARACTER component element: p%names(i)(1:3)
                sub = new_node(N_SUBSTR, cur_line(), cur_col())
                nodes(sub)%a = e
                p = p + 1
                r = parse_subscript()
                if (nodes(r)%kind /= N_RANGE) call error_here('expected a substring range, as in (i:j)')
                nodes(sub)%b = r
                call expect_op(')')
                e = sub
                return
            end if
        end do
    end subroutine parse_components

    !> ENUMERATION TYPE [[, access] ::] name, ENUMERATOR [::] names, ...,
    !> END ENUMERATION TYPE [name] (F2023).
    integer function parse_enum_type() result(s)
        integer :: e
        character(:), allocatable :: attr
        s = new_node(N_ENUM_TYPE, cur_line(), cur_col())
        p = p + 2
        if (is_op(0, ',')) then
            p = p + 1
            attr = expect_name('PUBLIC or PRIVATE')
            select case (attr)
            case ('public'); nodes(s)%ival = 2
            case ('private'); nodes(s)%ival = 1
            case default
                call error_here('an enumeration type can only be PUBLIC or PRIVATE, not '//upper_kw(attr))
            end select
            if (.not. is_op(0, '::')) call error_here('expected "::" after the attributes'//found())
        end if
        if (is_op(0, '::')) p = p + 1
        nodes(s)%name = expect_name('the name of the enumeration type')
        call expect_eos()
        do
            call skip_eos()
            if (tk(0) == T_EOF) call error_here('unexpected end of file: missing END ENUMERATION TYPE')
            if ((is_word(0, 'end') .and. is_word(1, 'enumeration')) .or. is_word(0, 'endenumeration')) exit
            if (is_word(0, 'end') .or. block_end() /= S_NONE) call error_here('missing END ENUMERATION TYPE')
            if (.not. is_word(0, 'enumerator')) &
                call error_here('only ENUMERATOR statements can be inside an ENUMERATION TYPE'//found())
            p = p + 1
            if (is_op(0, '::')) p = p + 1
            do
                if (tk(0) /= T_NAME) call error_here('expected an enumerator name'//found())
                e = new_node(N_ENTITY, cur_line(), cur_col())
                nodes(e)%name = tx(0)
                p = p + 1
                if (is_op(0, '=')) call error_here('the enumerators of an enumeration type cannot be given values')
                if (is_op(0, '(')) call error_here('an enumerator cannot be an array')
                call add_kid(s, e)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_eos()
        end do
        if (nkids(s) == 0) call error_here('an enumeration type must have at least one ENUMERATOR')
        if (is_word(0, 'endenumeration')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (.not. is_word(0, 'type')) call error_here('expected END ENUMERATION TYPE'//found())
        p = p + 1
        if (tk(0) == T_NAME) then
            if (tx(0) /= nodes(s)%name) call error_here('END ENUMERATION TYPE does not name this type, "'// &
                                                       nodes(s)%name//'"')
            p = p + 1
        end if
        call expect_eos()
    end function parse_enum_type

    !> TYPE [, attributes] [::] name, component declarations, END TYPE [name].
    integer function parse_type_def() result(s)
        integer :: line, col, d, stop_at, pn, j, dd
        character(:), allocatable :: tname, attr
        line = cur_line()
        col = cur_col()
        s = new_node(N_TYPEDEF, line, col)
        p = p + 1
        do while (is_op(0, ','))
            p = p + 1
            attr = expect_name('a type attribute')
            if (attr == 'extends' .or. attr == 'abstract' .or. attr == 'bind') &
                call std_require(2003, 'the '//upper_kw(attr)//' attribute of a type', cur_line(), cur_col())
            select case (attr)
            case ('public'); nodes(s)%ival = 2
            case ('private'); nodes(s)%ival = 1
            case ('extends')
                call expect_op('(')
                d = new_node(N_NAME, cur_line(), cur_col())
                nodes(d)%name = expect_name('a parent type')
                nodes(s)%a = d
                call expect_op(')')
            case ('abstract')
                nodes(s)%op = 1
            case ('bind')
                p = p - 1
                call parse_bind_spec()
                nodes(s)%d = 1
            case default
                call error_here('the '//upper_kw(attr)//' attribute of a type is not supported yet')
            end select
        end do
        if (is_op(0, '::')) p = p + 1
        tname = expect_name('a type name')
        if (is_op(0, '(')) then
            ! A parameterized derived type: its type parameters' names.
            p = p + 1
            d = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(s)%b = d
            do
                pn = new_node(N_NAME, cur_line(), cur_col())
                nodes(pn)%name = expect_name('a type parameter name')
                call add_kid(d, pn)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
        end if
        nodes(s)%name = tname
        call expect_eos()
        do
            call skip_eos()
            if (tk(0) == T_EOF) call error_here('unexpected end of file: missing END TYPE')
            ! (A label on a statement here: not a branch target.)
            if (tk(0) == T_INT) stop_at = read_label()
            if (is_word(0, 'contains') .and. tk(1) == T_EOS) then
                p = p + 2
                call parse_bindings(s)
                exit
            end if
            stop_at = block_end()
            if (stop_at == S_END_TYPE) exit
            if (stop_at /= S_NONE) call die(line, col, 'this TYPE has no matching END TYPE', EXIT_SOURCE_ERROR)
            if ((is_word(0, 'private') .or. is_word(0, 'sequence')) .and. tk(1) == T_EOS) then
                ! PRIVATE: the components are PRIVATE unless declared PUBLIC
                ! (c = 1). SEQUENCE asks for storage association, which sfort
                ! does not have, so it changes nothing.
                if (is_word(0, 'private')) nodes(s)%c = 1
                p = p + 2
                cycle
            end if
            d = parse_statement()
            if (nodes(d)%kind /= N_DECL) &
                call die(nodes(d)%line, nodes(d)%col, 'only component declarations can appear in a type definition', &
                         EXIT_SOURCE_ERROR)
            if (any([(nodes(kid(d, j))%d /= 0, j=1, nkids(d))])) then
                ! CHARACTER components name*n of lengths of their own: a
                ! declaration for each.
                do j = 1, nkids(d)
                    dd = new_node(N_DECL, nodes(d)%line, nodes(d)%col)
                    nodes(dd) = nodes(d)
                    nodes(dd)%nk = 0
                    deallocate (nodes(dd)%kids)
                    call add_kid(dd, kid(d, j))
                    if (nodes(kid(d, j))%d /= 0) call own_length(dd, kid(d, j))
                    call add_kid(s, dd)
                end do
            else
                call add_kid(s, d)
            end if
        end do
        if (block_end() /= S_END_TYPE) call die(line, col, 'this TYPE has no matching END TYPE', EXIT_SOURCE_ERROR)
        if (is_word(0, 'endtype')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= tname) call error_here('END TYPE name "'//tx(0)//'" does not match "'//tname//'"')
            p = p + 1
        end if
        call expect_eos()
    end function parse_type_def

    !> The type-bound procedures after CONTAINS in a type definition, up to END TYPE:
    !> PROCEDURE [, PASS[(arg)] | NOPASS | PUBLIC | PRIVATE | NON_OVERRIDABLE] [::] b [=> p], ...
    subroutine parse_bindings(t)
        integer, value :: t
        integer :: b, nm, flags, pass_arg, iface
        character(:), allocatable :: attr
        do
            call skip_eos()
            if (tk(0) == T_EOF) call error_here('unexpected end of file: missing END TYPE')
            if (block_end() == S_END_TYPE) exit
            if (tk(0) /= T_NAME) call error_here('expected a PROCEDURE binding'//found())
            select case (tx(0))
            case ('private', 'public')
                ! The default accessibility of the bindings; not checked yet.
                p = p + 1
                call expect_eos()
                cycle
            case ('generic')
                p = p + 1
                do while (is_op(0, ','))
                    p = p + 1
                    attr = expect_name('a binding attribute')
                    if (attr /= 'public' .and. attr /= 'private') &
                        call error_here('the '//upper_kw(attr)//' attribute is not allowed for GENERIC')
                end do
                call expect_op('::')
                if ((is_word(0, 'read') .or. is_word(0, 'write')) .and. is_op(1, '(')) &
                    call error_here('defined input/output, as in GENERIC :: WRITE(FORMATTED), is not supported yet')
                b = new_node(N_BINDING, cur_line(), cur_col())
                call set_name(b, generic_name())
                nodes(b)%ival = 4
                call expect_op('=>')
                do
                    nm = new_node(N_NAME, cur_line(), cur_col())
                    nodes(nm)%name = expect_name('a binding name')
                    call add_kid(b, nm)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
                call expect_eos()
                call add_kid(t, b)
                cycle
            case ('final')
                ! FINAL [::] name, ...
                p = p + 1
                if (is_op(0, '::')) p = p + 1
                b = new_node(N_BINDING, cur_line(), cur_col())
                nodes(b)%name = '$final'
                nodes(b)%ival = 8
                do
                    nm = new_node(N_NAME, cur_line(), cur_col())
                    nodes(nm)%name = expect_name('a final subroutine name')
                    call add_kid(b, nm)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
                call expect_eos()
                call add_kid(t, b)
                cycle
            case ('procedure')
                continue
            case default
                call error_here('expected a PROCEDURE binding'//found())
            end select
            p = p + 1
            iface = 0
            if (is_op(0, '(')) then
                p = p + 1
                iface = new_node(N_NAME, cur_line(), cur_col())
                nodes(iface)%name = expect_name('an interface name')
                call expect_op(')')
            end if
            flags = 0
            pass_arg = 0
            do while (is_op(0, ','))
                p = p + 1
                attr = expect_name('a binding attribute')
                select case (attr)
                case ('nopass')
                    flags = 1
                case ('pass')
                    if (is_op(0, '(')) then
                        p = p + 1
                        pass_arg = new_node(N_NAME, cur_line(), cur_col())
                        nodes(pass_arg)%name = expect_name('an argument name')
                        call expect_op(')')
                    end if
                case ('public', 'private', 'non_overridable')
                    continue
                case ('deferred')
                    if (iface == 0) call error_here('a DEFERRED binding needs an interface, as in PROCEDURE(name)')
                    flags = ior(flags, 2)
                case default
                    call error_here('the '//upper_kw(attr)//' binding attribute is not supported')
                end select
            end do
            if (is_op(0, '::')) p = p + 1
            do
                b = new_node(N_BINDING, cur_line(), cur_col())
                nodes(b)%name = expect_name('a binding name')
                nodes(b)%ival = flags
                nodes(b)%b = pass_arg
                nodes(b)%c = iface
                if (iface /= 0 .and. iand(flags, 2) == 0) &
                    call error_here('PROCEDURE(interface) bindings must be DEFERRED')
                if (is_op(0, '=>')) then
                    p = p + 1
                    nm = new_node(N_NAME, cur_line(), cur_col())
                    nodes(nm)%name = expect_name('a procedure name')
                    nodes(b)%a = nm
                end if
                call add_kid(t, b)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_eos()
        end do
    end subroutine parse_bindings

    !> Array constructor after "[" or "(/"; closer is "]" or "/".
    recursive integer function parse_constructor(l, c, closer) result(e)
        integer, value :: l, c
        character(*), intent(in) :: closer
        integer :: item
        e = new_node(N_ARRAY_CONS, l, c)
        ! Optional type-spec: [integer ::], [real(8) :: ...], [double precision :: ...]
        if (tk(0) == T_NAME) then
            if (.not. parse_type_spec(e, 'an array constructor')) then
                ! [name :: ...]: a derived or enumeration type.
                if (is_op(1, '::')) then
                    nodes(e)%op = BASE_DERIVED
                    nodes(e)%name = tx(0)
                    p = p + 2
                end if
            end if
        end if
        if (.not. at_closer()) then
            do
                item = parse_expr()
                call add_kid(e, item)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
        end if
        if (.not. at_closer()) call error_here('expected "'//trim(merge(']  ', '/) ', closer == ']'))//'"'//found())
        p = p + 1
        if (closer == '/') call expect_op(')')
        if (nkids(e) == 0 .and. nodes(e)%op == 0) &
            call error_here('an empty array constructor needs a type, as in [integer ::]')
    contains
        logical function at_closer()
            if (closer == ']') then
                at_closer = is_op(0, ']')
            else
                at_closer = is_op(0, '/') .and. is_op(1, ')')
            end if
        end function at_closer
    end function parse_constructor

    !> An intrinsic type-spec followed by "::" (as in an array constructor or a
    !> typed ALLOCATE): op of node e = its BASE_ type, a = kind expression, b =
    !> CHARACTER length expression; false (consuming nothing) if there is none.
    logical function parse_type_spec(e, where) result(found_spec)
        integer, value :: e
        character(*), intent(in) :: where
        integer :: j, kexpr, lexpr, lflags
        found_spec = .false.
        if (tk(0) /= T_NAME) return
        j = -1
        select case (tx(0))
        case ('integer', 'real', 'logical', 'doubleprecision', 'character', 'complex', 'doublecomplex')
            if (is_op(1, '::')) then
                j = 1
            else if (is_op(1, '(')) then
                if (is_op(after_parens(1), '::')) j = after_parens(1)
            end if
        case ('double')
            if ((is_word(1, 'precision') .or. is_word(1, 'complex')) .and. is_op(2, '::')) j = 2
        end select
        if (j < 0) return
        found_spec = .true.
        select case (tx(0))
        case ('integer'); nodes(e)%op = BASE_INTEGER
        case ('real'); nodes(e)%op = BASE_REAL
        case ('logical'); nodes(e)%op = BASE_LOGICAL
        case ('character'); nodes(e)%op = BASE_CHARACTER
        case ('complex'); nodes(e)%op = BASE_COMPLEX
        case ('doublecomplex'); nodes(e)%op = BASE_DCOMPLEX
        case default
            nodes(e)%op = BASE_DOUBLE
            if (is_word(1, 'complex')) nodes(e)%op = BASE_DCOMPLEX
        end select
        if (nodes(e)%op == BASE_CHARACTER) then
            p = p + 1
            call parse_char_selector(kexpr, lexpr, lflags)
            if (lflags /= 0) call error_here('the length in '//where//' must be a value')
            nodes(e)%a = kexpr
            nodes(e)%b = lexpr
            call expect_op('::')
        else if (is_op(1, '(')) then
            p = p + 2
            if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
            kexpr = parse_expr()
            nodes(e)%a = kexpr
            call expect_op(')')
            p = p + 1
        else
            p = p + j + 1
        end if
    end function parse_type_spec

    !> After "(" first "," : the rest of an implied-DO (items..., var = start, end [, step]).
    recursive integer function parse_implied_do(first, l, c) result(e)
        integer, value :: first, l, c
        integer :: item, var, x
        e = new_node(N_IMPLIED_DO, l, c)
        call add_kid(e, first)
        do
            call expect_op(',')
            if (tk(0) == T_NAME .and. is_op(1, '=')) exit
            item = parse_expr()
            call add_kid(e, item)
            if (.not. is_op(0, ',')) call error_here('an implied-DO needs a control "i = start, end"'// &
                                                     ', or complex literals are not supported yet')
        end do
        var = new_node(N_NAME, cur_line(), cur_col())
        nodes(var)%name = tx(0)
        nodes(e)%a = var
        p = p + 2
        x = parse_expr()
        nodes(e)%b = x
        call expect_op(',')
        x = parse_expr()
        nodes(e)%c = x
        if (is_op(0, ',')) then
            p = p + 1
            x = parse_expr()
            nodes(e)%d = x
        end if
        call expect_op(')')
    end function parse_implied_do

    integer function unary(op, a, l, c) result(e)
        integer, value :: op, a, l, c
        e = new_node(N_UNARY, l, c)
        nodes(e)%op = op
        nodes(e)%a = a
    end function unary

    integer function binary(op, a, b, l, c) result(e)
        integer, value :: op, a, b, l, c
        e = new_node(N_BINARY, l, c)
        nodes(e)%op = op
        nodes(e)%a = a
        nodes(e)%b = b
    end function binary

end module sf_parser
