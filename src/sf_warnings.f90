! SPDX-License-Identifier: MIT
!> Warnings found from the syntax tree alone, before compiling (see the -W
!> options in sf_base): a procedure's variables initialized in their
!> declarations (-Wimplicit-save); a variable tested in one operand of .AND.
!> or .OR., or in MERGE's mask, and used where the test was to protect it
!> (-Wshort-circuit, -Wmerge-guard); and from a flow analysis of each
!> program unit, variables read where some path has not set them
!> (-Wmaybe-uninitialized) and INTENT(OUT) dummies and function results some
!> path leaves unset (-Wintent-out-unset); local variables and named
!> constants nothing refers to (-Wunused, -Wunused-parameter), and
!> variables only set (-Wunused-but-set-variable), dummy arguments never
!> used (-Wunused-dummy-argument) and PRIVATE module entities the module
!> never uses (-Wunused-private); and with the types the backend's
!> typing pass gives the tree, INTEGER quotients converted to REAL
!> (-Winteger-division), inexact default REAL constants converted to a
!> higher kind (-Wprecision-loss), CHARACTER values truncated
!> (-Wcharacter-truncation) and formats whose data edit descriptors do not
!> match the output items (-Wformat-reversion, -Wformat-unused).
module sf_warnings
    use sf_base, only: warning, warning_on, place, W_IMPLICIT_SAVE, W_SHORT_CIRCUIT, W_MERGE_GUARD, &
                       W_MAYBE_UNINITIALIZED, W_INTENT_OUT_UNSET, W_INTEGER_DIVISION, W_PRECISION_LOSS, &
                       W_CHARACTER_TRUNCATION, W_FORMAT_REVERSION, W_FORMAT_UNUSED, W_UNNAMED_OPTIONAL, W_UNUSED, &
                       W_UNUSED_PARAMETER, W_UNUSED_BUT_SET, W_UNUSED_DUMMY, W_UNUSED_PRIVATE, W_UNUSED_LABEL, &
                       W_UNUSED_ONLY, W_MISSING_INTENT, W_COULD_BE_INTENT_IN, W_COULD_BE_INTENT_OUT, &
                       W_CONVERSION, W_IMPLICIT_OPEN, W_UNREACHABLE, W_ZEROTRIP, W_UNGUARDED_OPTIONAL, W_SHADOW, &
                       W_REPEATED_IF, W_COULD_BE_ASSUMED_SHAPE, local_line, i8, sp, dp, qp, int_str
    use sf_ast
    use sf_std, only: STANDARD_FUNCTIONS
    use sf_unused, only: unused_locals, set_only_locals, block_scopes, unused_dummies, fixed_interfaces, &
                         unused_private, unused_labels, unused_only
    use sf_typing, only: ann, tinfo_t, name_tinfo, TT_INT, TT_REAL, TT_COMPLEX, TT_CHAR, TT_DERIVED, TT_NONE, &
                         optional_keywords, why_t, dummy_in, dummy_out, dummy_inout, dummy_procedure, &
                         CALLEE_INTRINSIC, dummy_fixed, assumable_dummy
    use sf_format, only: format_t, parse_format, ED_DATA, ED_GSTART, ED_GEND
    implicit none
    private
    public :: tree_warnings

    !> Intrinsic functions that ask about an argument without its value (or
    !> whose first argument need not be defined).
    character(*), parameter :: INQUIRY = ' allocated associated present size shape lbound ubound kind len bit_size' // &
        ' digits epsilon huge tiny precision range radix maxexponent minexponent rank storage_size' // &
        ' is_contiguous loc c_loc c_funloc c_sizeof sizeof new_line same_type_as extends_type_of lcobound' // &
        ' ucobound image_index this_image coshape '

    !> A variable of the flow analysis: a local variable (or INTENT(OUT)
    !> dummy, or function result) with no initial value.
    type :: var_t
        character(:), allocatable :: name
        logical :: array = .false., char = .false., out = .false., result = .false.
        integer :: at = 0
        logical :: reported = .false.
    end type var_t

    !> The state of the variables at a point of the unit: for each, bit 1 if
    !> some path reaches it with the variable unset, bit 2 if some path with
    !> it set. live is false where no path reaches. f lists the conditions
    !> known on every path reaching it (facts: +k for fact k true, -k false);
    !> g(:, v), for a variable with bit 1, facts true on every path that
    !> reaches it with v unset (besides those of f; 0 for none), so that a
    !> branch on the opposite of one has v set (as in IF (N > 0) X = 1 ...
    !> IF (N > 0) Y = X).
    type :: flow_t
        integer, allocatable :: s(:), g(:, :), f(:)
        logical :: live = .true.
    end type flow_t
    integer, parameter :: MAXG = 8

    !> A condition the flow analysis follows: its text, made canonical (see
    !> fact_text), and the names it refers to.
    type :: fact_t
        character(:), allocatable :: text, names
        !> For name == constant (an INTEGER, CHARACTER or LOGICAL literal):
        !> the name and the constant's text; else ''.
        character(:), allocatable :: eq_name, eq_value
    end type fact_t

    !> A construct that EXIT (and CYCLE, for loops) may leave: the states of
    !> those statements, joined.
    type :: target_t
        character(:), allocatable :: name
        logical :: loop = .false.
        type(flow_t) :: exits, cycles
    end type target_t

    type(var_t), allocatable :: vars(:)
    integer :: nv = 0
    type(target_t), allocatable :: targets(:)
    integer :: ntargets = 0
    !> Whether a pass of a loop body reports (the last, once the states at
    !> its start are known).
    logical :: quiet = .false.
    !> The conditions of the unit analyzed; the names a condition may refer
    !> to (those nothing but the unit's own statements change: its dummies
    !> and local variables, not in COMMON, EQUIVALENCE or the like); whether
    !> an undeclared name is a local variable (an external procedure or main
    !> program without USE); its arrays.
    type(fact_t), allocatable :: facts(:)
    integer :: nfacts = 0
    !> fact_of of each node of the unit once found (fact + 1 + nodes' size
    !> where it is found, so that 0 means not yet), and those nodes.
    integer, allocatable :: fact_cache(:), cached(:)
    integer :: ncached = 0
    !> The names each statement or condition may change (see effects and
    !> side_effects), found once per node: change_slot(n) indexes changes.
    type :: names_t
        character(:), allocatable :: s
        integer :: node = 0
    end type names_t
    integer, allocatable :: change_slot(:)
    type(names_t), allocatable :: changes(:)
    integer :: nchanges = 0
    character(:), allocatable :: fact_locals, fact_arrays
    logical :: implicit_locals = .false.
    !> How many CONTAINS the units being walked are inside.
    integer :: hosted = 0
    !> The labels branched to (GO TO, arithmetic IF, ERR=, END=, EOR=), and
    !> for each the states of those branches, joined.
    integer, allocatable :: lab_num(:)
    type(flow_t), allocatable :: lab_st(:)
    integer :: nlab = 0
    !> The unit analyzed, and the states at its exits for -Wintent-out-unset.
    integer :: unit_node = 0
    type(flow_t) :: at_exits
    !> The procedures of the file (N_FUNCTION nodes), for the INTENT of their
    !> dummies.
    integer, allocatable :: procs(:)
    integer :: nprocs = 0
    logical, allocatable :: seen(:)
    !> `-Wunguarded-optional`: the unit being checked, its OPTIONAL dummies and
    !> those already reported (" a b ").
    integer :: opt_unit = 0
    character(:), allocatable :: opt_names, opt_warned
    !> The units enclosing the statement the typed warnings look at
    !> (module, procedure, internal procedure), for declarations.
    integer :: scopes(32), nscopes = 0
    !> The format format_items looks at.
    type(format_t), target :: current_fmt
    !> The procedures whose interfaces others fix (fixed_interfaces), for
    !> -Wunused-dummy-argument.
    character(:), allocatable :: fixed_names
    !> For -Wimplicit-open: the constant units of READ and WRITE statements
    !> (unit, line, column), those of OPEN statements, and whether an OPEN
    !> has a unit that is not constant (which may be any).
    integer, allocatable :: io_units(:, :), open_units(:)
    integer :: nio_units = 0
    logical :: open_unknown = .false.

contains

    !> The warnings of the parsed program root that need only its tree.
    subroutine tree_warnings(root)
        integer, intent(in) :: root
        allocate (seen(size(nodes)))
        seen = .false.
        nprocs = 0
        allocate (procs(16))
        call find_procs(root)
        seen = .false.
        if (warning_on(W_UNUSED_DUMMY) .or. warning_on(W_COULD_BE_INTENT_IN) .or. warning_on(W_COULD_BE_INTENT_OUT)) &
            fixed_names = fixed_interfaces()
        if (warning_on(W_SHORT_CIRCUIT) .or. warning_on(W_MERGE_GUARD)) call guards(root)
        call units(root)
        if (warning_on(W_UNUSED_LABEL)) call unused_format_labels()
        if (warning_on(W_INTEGER_DIVISION) .or. warning_on(W_PRECISION_LOSS) .or. &
            warning_on(W_CHARACTER_TRUNCATION) .or. warning_on(W_FORMAT_REVERSION) .or. &
            warning_on(W_FORMAT_UNUSED) .or. warning_on(W_UNNAMED_OPTIONAL) .or. warning_on(W_CONVERSION) .or. &
            warning_on(W_IMPLICIT_OPEN)) then
            seen = .false.
            nscopes = 0
            nio_units = 0
            open_units = [integer ::]
            open_unknown = .false.
            call typed(root)
            if (warning_on(W_IMPLICIT_OPEN)) call implicit_opens()
        end if
        deallocate (seen, procs)
    end subroutine tree_warnings

    !> The procedures under n.
    recursive subroutine find_procs(n)
        integer, intent(in) :: n
        integer :: i
        integer, allocatable :: tmp(:)
        if (n <= 0) return
        select case (nodes(n)%kind)
        case (N_FILE, N_MODULE, N_PROGRAM, N_CONTAINS)
            do i = 1, nkids(n)
                call find_procs(kid(n, i))
            end do
        case (N_FUNCTION)
            if (nprocs == size(procs)) then
                allocate (tmp(2*nprocs))
                tmp(1:nprocs) = procs(1:nprocs)
                call move_alloc(tmp, procs)
            end if
            nprocs = nprocs + 1
            procs(nprocs) = n
            do i = 1, nkids(n)
                if (nodes(kid(n, i))%kind == N_CONTAINS) call find_procs(kid(n, i))
            end do
        end select
    end subroutine find_procs

    !> Each program unit under n (procedures, internal ones too, and the main
    !> program): -Wimplicit-save and the flow analysis.
    recursive subroutine units(n)
        integer, intent(in) :: n
        integer :: i
        if (n <= 0) return
        ! (Not a module read from its .mod file: interfaces, no bodies.)
        if (nodes(n)%kind /= N_FILE .and. from_mod_file(n)) return
        select case (nodes(n)%kind)
        case (N_FILE, N_MODULE, N_CONTAINS)
            if (nodes(n)%kind == N_MODULE .and. warning_on(W_UNUSED_PRIVATE)) call unused_module(n)
            if (nodes(n)%kind == N_MODULE .and. warning_on(W_UNUSED_ONLY)) call unused_imports(n)
            if (nodes(n)%kind == N_MODULE .and. warning_on(W_SHADOW)) call shadowed_module(n)
            if (nodes(n)%kind == N_CONTAINS) hosted = hosted + 1
            do i = 1, nkids(n)
                call units(kid(n, i))
            end do
            if (nodes(n)%kind == N_CONTAINS) hosted = hosted - 1
        case (N_FUNCTION, N_PROGRAM)
            if (nodes(n)%kind == N_FUNCTION .and. warning_on(W_UNUSED_DUMMY)) call unused_args(n)
            if (warning_on(W_UNUSED_LABEL)) call unused_unit_labels(n)
            if (warning_on(W_UNREACHABLE) .or. warning_on(W_ZEROTRIP)) call unreachable(n, n)
            if (nodes(n)%kind == N_FUNCTION .and. warning_on(W_UNGUARDED_OPTIONAL)) call unguarded_optional(n)
            if (nodes(n)%kind == N_FUNCTION .and. (warning_on(W_MISSING_INTENT) .or. &
                warning_on(W_COULD_BE_INTENT_IN) .or. warning_on(W_COULD_BE_INTENT_OUT))) call intents(n)
            if (warning_on(W_UNUSED_ONLY)) call unused_imports(n)
            if (nodes(n)%kind == N_FUNCTION .and. warning_on(W_IMPLICIT_SAVE)) call implicit_save(n)
            if (nodes(n)%kind == N_FUNCTION .and. warning_on(W_REPEATED_IF)) call repeated_ifs(n, n)
            if (nodes(n)%kind == N_FUNCTION .and. warning_on(W_COULD_BE_ASSUMED_SHAPE)) call assumable_dummies(n)
            if (warning_on(W_MAYBE_UNINITIALIZED) .or. warning_on(W_INTENT_OUT_UNSET)) call flow_unit(n)
            if (warning_on(W_UNUSED) .or. warning_on(W_UNUSED_PARAMETER) .or. warning_on(W_UNUSED_BUT_SET)) &
                call unused_unit(n)
            do i = 1, nkids(n)
                if (nodes(kid(n, i))%kind == N_CONTAINS) call units(kid(n, i))
            end do
        end select
    end subroutine units

    !> `-Wcould-be-assumed-shape`: the explicit-shape dummies of procedure f
    !> that could be assumed shape, x(:) for x(n), meaning the same
    !> (assumable_dummy; the Fortran backend's --assumed-shape).
    subroutine assumable_dummies(f)
        integer, intent(in) :: f
        integer :: q, d, e
        do q = 1, nkids(f)
            d = kid(f, q)
            if (nodes(d)%kind /= N_DECL) cycle
            do e = 1, nkids(d)
                if (nodes(kid(d, e))%b == 0 .and. nodes(d)%b == 0) cycle
                if (.not. assumable_dummy(f, nodes(kid(d, e))%name)) cycle
                call warning(W_COULD_BE_ASSUMED_SHAPE, nodes(kid(d, e))%line, nodes(kid(d, e))%col, &
                             'dummy argument "'//nodes(kid(d, e))%name//'" could be assumed shape: every call '// &
                             'passes an array, and only its elements and bounded sections are used')
            end do
        end do
    end subroutine assumable_dummies

    !> `-Wrepeated-if`: in the blocks under n, of procedure f, successive IF
    !> constructs of one block, without a name, the later without a label,
    !> that test the same condition, which nothing in f can change (its
    !> names dummies nothing changes, dummy_in; no reference but to
    !> intrinsics, no defined operator): one IF construct of their blocks
    !> does the same, as the Fortran backend writes it. Reported at the
    !> first of each run.
    recursive subroutine repeated_ifs(f, n)
        integer, intent(in) :: f, n
        integer :: i, j, a, b, last
        if (n <= 0) return
        i = 1
        do while (i <= nkids(n))
            a = kid(n, i)
            last = i
            if (plain_if(a)) then
                if (fixed_cond(nodes(kid(a, 1))%a)) then
                    do j = i + 1, nkids(n)
                        b = kid(n, j)
                        if (.not. plain_if(b)) exit
                        if (nodes(b)%label /= 0) exit
                        if (.not. same_expr(nodes(kid(a, 1))%a, nodes(kid(b, 1))%a)) exit
                        last = j
                    end do
                end if
            end if
            if (last > i) then
                if (last == i + 1) then
                    call warning(W_REPEATED_IF, nodes(a)%line, nodes(a)%col, 'the IF construct at line '// &
                                 int_str(int(local_line(nodes(kid(n, last))%line), kind=i8))// &
                                 ' tests the same condition, which nothing changes: they can be one IF construct')
                else
                    call warning(W_REPEATED_IF, nodes(a)%line, nodes(a)%col, 'the '// &
                                 int_str(int(last - i, kind=i8))//' IF constructs after this one, to line '// &
                                 int_str(int(local_line(nodes(kid(n, last))%line), kind=i8))// &
                                 ', test the same condition, which nothing changes: they can be one IF construct')
                end if
            end if
            ! (The blocks inside, not internal procedures or interface bodies.)
            do j = i, last
                select case (nodes(kid(n, j))%kind)
                case (N_CONTAINS, N_FUNCTION, N_INTERFACE, N_DECL)
                case default
                    call repeated_ifs(f, kid(n, j))
                end select
            end do
            i = last + 1
        end do
    contains
        !> Whether x is an IF construct of one block, without a name.
        logical function plain_if(x) result(ok)
            integer, intent(in) :: x
            ok = .false.
            if (nodes(x)%kind /= N_IF) return
            if (nodes(x)%ival == 1 .or. nkids(x) /= 1) return
            if (nodes(kid(x, 1))%a == 0) return
            if (allocated(nodes(x)%name)) then
                if (len(nodes(x)%name) > 0) return
            end if
            ok = .true.
        end function plain_if

        !> Whether expression x has a value nothing in f can change.
        recursive logical function fixed_cond(x) result(ok)
            integer, intent(in) :: x
            integer :: q, args
            ok = .false.
            if (x <= 0) return
            select case (nodes(x)%kind)
            case (N_INT, N_REAL, N_LOGIC, N_STR)
                ok = .true.
            case (N_NAME)
                args = nodes(f)%a
                if (args <= 0) return
                do q = 1, nkids(args)
                    if (nodes(kid(args, q))%name == nodes(x)%name) then
                        ok = dummy_fixed(f, nodes(x)%name)
                        return
                    end if
                end do
            case (N_BINARY, N_UNARY)
                if (nodes(x)%op == OP_DEFINED) return
                ok = fixed_cond(nodes(x)%a)
                if (ok .and. nodes(x)%kind == N_BINARY) ok = fixed_cond(nodes(x)%b)
            case (N_CALL)
                if (x > size(ann)) return
                if (ann(x)%callee /= CALLEE_INTRINSIC) return
                do q = 1, nkids(x)
                    if (.not. fixed_cond(kid(x, q))) return
                end do
                ok = .true.
            end select
        end function fixed_cond

        !> Whether expressions x and y are written alike.
        recursive logical function same_expr(x, y) result(ok)
            integer, intent(in) :: x, y
            integer :: q
            ok = x == y
            if (x <= 0 .or. y <= 0) return
            ok = .false.
            if (nodes(x)%kind /= nodes(y)%kind .or. nodes(x)%op /= nodes(y)%op) return
            if (nodes(x)%ival /= nodes(y)%ival) return
            if (allocated(nodes(x)%name) .neqv. allocated(nodes(y)%name)) return
            if (allocated(nodes(x)%name)) then
                if (nodes(x)%name /= nodes(y)%name .or. len(nodes(x)%name) /= len(nodes(y)%name)) return
            end if
            if (nkids(x) /= nkids(y)) return
            if (.not. same_expr(nodes(x)%a, nodes(y)%a)) return
            if (.not. same_expr(nodes(x)%b, nodes(y)%b)) return
            do q = 1, nkids(x)
                if (.not. same_expr(kid(x, q), kid(y, q))) return
            end do
            ok = .true.
        end function same_expr
    end subroutine repeated_ifs

    !> The INTENTs of the dummy arguments of procedure f: `-Wmissing-intent`,
    !> a data object (not a procedure, POINTER or VALUE) with none, and the
    !> INTENT it can have where the body shows it (IN: nothing changes it;
    !> OUT: a whole new value first; INOUT: every call changes it);
    !> `-Wcould-be-intent-in` and `-Wcould-be-intent-out`, an INTENT(INOUT)
    !> one that nothing changes, or whose value on entry is never used. Not
    !> those of a procedure whose interface others fix (fixed_names), nor of
    !> a separate module procedure (its interface body's).
    subroutine intents(f)
        integer, intent(in) :: f
        integer :: k, args, a, st, e, q, at
        integer(i8) :: b
        character(:), allocatable :: nm
        logical :: fixed
        args = nodes(f)%a
        if (args <= 0) return
        if (index(nodes(f)%name, ' ') > 0) return
        fixed = iand(nodes(f)%ival, int(FN_MODULE + FN_MODPROC + FN_SEPARATE + FN_FROMSUB, kind=i8)) /= 0
        if (allocated(fixed_names)) fixed = fixed .or. index(fixed_names, '|'//nodes(f)%name//'|') > 0
        do k = 1, nkids(args)
            a = kid(args, k)
            nm = nodes(a)%name
            if (nm == '*') cycle
            if (dummy_procedure(f, nm)) cycle
            ! (Its declaration's attributes; none if implicitly typed.)
            b = 0
            at = a
            do q = 1, nkids(f)
                st = kid(f, q)
                ! (A dummy procedure's interface body.)
                if (nodes(st)%kind == N_INTERFACE) then
                    do e = 1, nkids(st)
                        if (nodes(kid(st, e))%kind == N_FUNCTION .and. nodes(kid(st, e))%name == nm) &
                            b = ior(b, int(DECL_EXTERNAL, kind=i8))
                    end do
                end if
                if (nodes(st)%kind /= N_DECL) cycle
                do e = 1, nkids(st)
                    if (nodes(kid(st, e))%name /= nm) cycle
                    b = ior(b, nodes(st)%ival)
                    if (nodes(st)%op == BASE_PROCEDURE) b = ior(b, int(DECL_EXTERNAL, kind=i8))
                    at = kid(st, e)
                end do
            end do
            if (iand(b, int(DECL_EXTERNAL + DECL_VALUE, kind=i8)) /= 0) cycle
            if (iand(b, int(DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT, kind=i8)) == 0) then
                if (iand(b, int(DECL_POINTER, kind=i8)) /= 0) cycle
                if (dummy_in(f, nm)) then
                    call warning(W_MISSING_INTENT, nodes(at)%line, nodes(at)%col, 'dummy argument "'//nm// &
                                 '" has no INTENT; nothing changes it, so it can be INTENT(IN)')
                else if (dummy_out(f, nm)) then
                    call warning(W_MISSING_INTENT, nodes(at)%line, nodes(at)%col, 'dummy argument "'//nm// &
                                 '" has no INTENT; its value on entry is never used, so it can be INTENT(OUT)')
                else if (dummy_inout(f, nm)) then
                    call warning(W_MISSING_INTENT, nodes(at)%line, nodes(at)%col, 'dummy argument "'//nm// &
                                 '" has no INTENT; it is changed, so it can be INTENT(INOUT)')
                else
                    call warning(W_MISSING_INTENT, nodes(at)%line, nodes(at)%col, 'dummy argument "'//nm// &
                                 '" has no INTENT')
                end if
            else if (iand(b, int(DECL_INTENT_INOUT, kind=i8)) /= 0 .and. .not. fixed) then
                if (dummy_in(f, nm, inout=.true.)) then
                    call warning(W_COULD_BE_INTENT_IN, nodes(at)%line, nodes(at)%col, 'dummy argument "'//nm// &
                                 '" is INTENT(INOUT) but nothing changes it; it can be INTENT(IN)')
                else if (dummy_out(f, nm, inout=.true.)) then
                    call warning(W_COULD_BE_INTENT_OUT, nodes(at)%line, nodes(at)%col, 'dummy argument "'//nm// &
                                 '" is INTENT(INOUT) but its value on entry is never used; it can be INTENT(OUT)')
                end if
            end if
        end do
    end subroutine intents

    !> `-Wunused-label`: the labeled statements of unit u nothing branches to
    !> (as gfortran's).
    subroutine unused_unit_labels(u)
        integer, intent(in) :: u
        integer, allocatable :: stmts(:)
        integer :: k
        call unused_labels(u, stmts)
        do k = 1, size(stmts)
            call warning(W_UNUSED_LABEL, nodes(stmts(k))%line, nodes(stmts(k))%col, 'label '// &
                         int_str(int(nodes(stmts(k))%label, kind=i8))//' defined but not used')
        end do
    end subroutine unused_unit_labels

    !> `-Wunused-label`: the FORMAT statements nothing refers to (which the
    !> parser found, having no nodes).
    subroutine unused_format_labels()
        integer :: k
        do k = 1, nunused_formats
            call warning(W_UNUSED_LABEL, unused_formats(2, k), unused_formats(3, k), 'label '// &
                         int_str(int(unused_formats(1, k), kind=i8))//' defined but not used')
        end do
    end subroutine unused_format_labels

    !> `-Wunused-only`: the names of the ONLY lists of unit u that nothing in
    !> it refers to (gfortran reports those of variables and named constants,
    !> under -Wunused-variable and -Wunused-parameter).
    subroutine unused_imports(u)
        integer, intent(in) :: u
        integer, allocatable :: ents(:), uses(:)
        integer :: k
        call unused_only(u, ents, uses)
        do k = 1, size(ents)
            call warning(W_UNUSED_ONLY, nodes(ents(k))%line, nodes(ents(k))%col, 'unused name "'// &
                         nodes(ents(k))%name//'" from module "'//nodes(uses(k))%name//'"')
        end do
    end subroutine unused_imports

    !> `-Wunused` and `-Wunused-parameter`: the local variables and named
    !> constants of unit u, and of its BLOCK constructs, that nothing refers
    !> to; `-Wunused-but-set-variable`: the variables only set.
    subroutine unused_unit(u)
        integer, intent(in) :: u
        integer, allocatable :: ents(:), decls(:), blocks(:), at(:), how(:)
        logical, allocatable :: constant(:)
        character(*), parameter :: VERB(3) = [character(9) :: 'set', 'allocated', 'read']
        integer :: b, k
        call block_scopes(u, blocks)
        blocks = [u, blocks]
        do b = 1, size(blocks)
            if (warning_on(W_UNUSED_BUT_SET)) then
                call set_only_locals(blocks(b), ents, at, how)
                do k = 1, size(ents)
                    call warning(W_UNUSED_BUT_SET, nodes(at(k))%line, nodes(at(k))%col, 'variable "'// &
                                 nodes(ents(k))%name//'" is '//trim(VERB(how(k)))//' but never used')
                end do
            end if
            call unused_locals(blocks(b), ents, decls, constant)
            do k = 1, size(ents)
                if (constant(k)) then
                    if (.not. warning_on(W_UNUSED_PARAMETER)) cycle
                    call warning(W_UNUSED_PARAMETER, nodes(ents(k))%line, nodes(ents(k))%col, &
                                 'unused parameter "'//nodes(ents(k))%name//'"')
                else
                    if (.not. warning_on(W_UNUSED)) cycle
                    call warning(W_UNUSED, nodes(ents(k))%line, nodes(ents(k))%col, &
                                 'unused variable "'//nodes(ents(k))%name//'"')
                end if
            end do
        end do
    end subroutine unused_unit

    !> Whether node n comes from a module's .mod file, which sfort reads
    !> for a module without source: interfaces only.
    logical function from_mod_file(n) result(yes)
        integer, intent(in) :: n
        character(:), allocatable :: where
        integer :: at
        yes = .false.
        if (nodes(n)%line <= 0) return
        call place(nodes(n)%line, where, at)
        if (len(where) < 4) return
        yes = where(len(where) - 3:) == '.mod'
    end function from_mod_file

    !> `-Wunused-dummy-argument`: the dummy arguments of procedure f nothing
    !> in it refers to.
    subroutine unused_args(f)
        integer, intent(in) :: f
        integer, allocatable :: at(:)
        integer :: k
        call unused_dummies(f, fixed_names, at)
        do k = 1, size(at)
            call warning(W_UNUSED_DUMMY, nodes(at(k))%line, nodes(at(k))%col, &
                         'unused dummy argument "'//nodes(at(k))%name//'"')
        end do
    end subroutine unused_args

    !> `-Wunused-private`: the PRIVATE entities of module m that nothing in
    !> it refers to; without a reference from outside they are dead code,
    !> or lack a PUBLIC.
    subroutine unused_module(m)
        integer, intent(in) :: m
        integer, allocatable :: ents(:)
        character(17), allocatable :: what(:)
        integer :: k
        call unused_private(m, ents, what)
        do k = 1, size(ents)
            call warning(W_UNUSED_PRIVATE, nodes(ents(k))%line, nodes(ents(k))%col, &
                         'unused PRIVATE '//trim(what(k))//' "'//nodes(ents(k))%name//'"')
        end do
    end subroutine unused_module

    ! ---------------------------------------------------------------- SAVE

    !> `-Wimplicit-save`: a variable of procedure f initialized in its
    !> declaration has the SAVE attribute (F2018 8.5.16), so it keeps its
    !> value between calls instead of starting from it on each; one declared
    !> SAVE, or saved by a SAVE statement, is meant to. Not a pointer
    !> initialized to NULL(), whose association is what is kept.
    subroutine implicit_save(f)
        integer, intent(in) :: f
        call decls(f)
    contains
        recursive subroutine decls(u)
            integer, intent(in) :: u
            integer :: i, j, s, e
            do i = 1, nkids(u)
                s = kid(u, i)
                if (nodes(s)%kind == N_BLOCK) then
                    call decls(s)
                    cycle
                end if
                if (nodes(s)%kind /= N_DECL) cycle
                if (iand(nodes(s)%ival, int(DECL_PARAMETER + DECL_SAVE, kind=i8)) /= 0) cycle
                do j = 1, nkids(s)
                    e = kid(s, j)
                    if (nodes(e)%kind /= N_ENTITY .or. nodes(e)%a == 0) cycle
                    if (nodes(e)%ival == 1) cycle
                    call warning(W_IMPLICIT_SAVE, nodes(e)%line, nodes(e)%col, '"'//nodes(e)%name// &
                                 '" has the SAVE attribute from its initializer: it keeps its value between '// &
                                 'calls, and is not initialized again on each call')
                end do
            end do
        end subroutine decls
    end subroutine implicit_save

    ! ---------------------------------------------------------- the guards

    !> -Wshort-circuit and -Wmerge-guard under n: Fortran may evaluate both
    !> operands of .AND. and .OR. (F2018 10.1.5.4.2, 10.1.7), and evaluates
    !> every argument of MERGE, so a test in one does not protect the other.
    recursive subroutine guards(n)
        integer, intent(in) :: n
        integer :: i
        if (n <= 0 .or. n > size(nodes)) return
        if (seen(n)) return
        seen(n) = .true.
        if (nodes(n)%kind == N_BINARY) then
            if (nodes(n)%op == OP_AND .or. nodes(n)%op == OP_OR) call check_logical(n)
        else if (nodes(n)%kind == N_CALL) then
            if (nodes(n)%name == 'merge' .and. nkids(n) == 3) call check_merge(n)
        end if
        call guards(nodes(n)%a)
        call guards(nodes(n)%b)
        call guards(cfield(n))
        call guards(dfield(n))
        do i = 1, nkids(n)
            call guards(kid(n, i))
        end do
    end subroutine guards

    !> a .AND. b, a .OR. b: what b uses that a tests.
    subroutine check_logical(n)
        integer, intent(in) :: n
        character(:), allocatable :: msg, op
        op = '.AND.'
        if (nodes(n)%op == OP_OR) op = '.OR.'
        msg = guarded_use(nodes(n)%a, nodes(n)%op == OP_AND, nodes(n)%b, 'the first')
        if (len(msg) > 0) call warning(W_SHORT_CIRCUIT, nodes(n)%line, nodes(n)%col, 'the second operand of '//op// &
                                       ' '//msg//': Fortran may evaluate both operands; nest IF statements instead')
    end subroutine check_logical

    !> MERGE(tsource, fsource, mask): what tsource uses that mask tests true,
    !> and fsource what mask tests false.
    subroutine check_merge(n)
        integer, intent(in) :: n
        integer :: ts, fs, mk, i, x
        character(:), allocatable :: msg
        ts = kid(n, 1)
        fs = kid(n, 2)
        mk = kid(n, 3)
        do i = 1, 3
            x = kid(n, i)
            if (nodes(x)%kind /= N_KWARG) cycle
            select case (nodes(x)%name)
            case ('tsource'); ts = nodes(x)%a
            case ('fsource'); fs = nodes(x)%a
            case ('mask'); mk = nodes(x)%a
            end select
        end do
        msg = guarded_use(mk, .true., ts, 'MASK')
        if (len(msg) > 0) then
            call warning(W_MERGE_GUARD, nodes(n)%line, nodes(n)%col, 'MERGE evaluates all its arguments: TSOURCE '// &
                         msg//'; use an IF statement or a conditional expression instead')
            return
        end if
        msg = guarded_use(mk, .false., fs, 'MASK')
        if (len(msg) > 0) call warning(W_MERGE_GUARD, nodes(n)%line, nodes(n)%col, &
                                       'MERGE evaluates all its arguments: FSOURCE '//msg// &
                                       '; use an IF statement or a conditional expression instead')
    end subroutine check_merge

    !> What e uses that test t protects, where e is evaluated only when t is
    !> true (when_true) or false: a variable whose ALLOCATED, ASSOCIATED or
    !> PRESENT t tests, used other than in such an inquiry; or one t compares,
    !> used as a subscript or a divisor. '' for none; else the words, as
    !> 'uses "x", which the first tests with ALLOCATED'.
    function guarded_use(t, when_true, e, who) result(msg)
        integer, intent(in) :: t, e
        logical, intent(in) :: when_true
        character(*), intent(in) :: who
        character(:), allocatable :: msg
        character(:), allocatable :: names, how
        integer :: k, p
        character(:), allocatable :: v, rest
        msg = ''
        names = ' '
        call tested(t, when_true, names)
        ! names: " i:inquiry-name x:compare ..." entries.
        rest = names
        do
            rest = adjustl(rest)
            if (len_trim(rest) == 0) exit
            p = index(rest, ' ')
            v = rest(1:p - 1)
            rest = rest(p:)
            k = index(v, ':')
            how = v(k + 1:)
            v = v(1:k - 1)
            if (how == 'compare') then
                if (in_subscript(e, v)) then
                    msg = 'uses "'//v//'" as a subscript, which '//who//' tests'
                    return
                end if
                if (in_divisor(e, v)) then
                    msg = 'divides by "'//v//'", which '//who//' tests'
                    return
                end if
            else if (uses_name(e, v)) then
                msg = 'uses "'//v//'", which '//who//' tests with '//upper(how)
                return
            end if
        end do
    end function guarded_use

    !> The variables test t protects when it is true (when_true) or false,
    !> added to names as "v:how" (how = allocated, associated, present or
    !> compare).
    recursive subroutine tested(t, when_true, names)
        integer, intent(in) :: t
        logical, intent(in) :: when_true
        character(:), allocatable, intent(inout) :: names
        integer :: x
        x = unparen(t)
        if (x <= 0) return
        select case (nodes(x)%kind)
        case (N_BINARY)
            select case (nodes(x)%op)
            case (OP_AND)
                ! (Both true when the .AND. is.)
                if (when_true) then
                    call tested(nodes(x)%a, .true., names)
                    call tested(nodes(x)%b, .true., names)
                end if
            case (OP_OR)
                if (.not. when_true) then
                    call tested(nodes(x)%a, .false., names)
                    call tested(nodes(x)%b, .false., names)
                end if
            case (OP_LT, OP_LE, OP_GT, OP_GE)
                call compared(x)
            case (OP_NE)
                if (when_true) call compared(x)
            case (OP_EQ)
                if (.not. when_true) call compared(x)
            end select
        case (N_UNARY)
            if (nodes(x)%op == OP_NOT) call tested(nodes(x)%a, .not. when_true, names)
        case (N_CALL)
            if (.not. when_true) return
            select case (nodes(x)%name)
            case ('allocated', 'associated', 'present')
                if (nkids(x) < 1) return
                call add(arg_name(kid(x, 1)), nodes(x)%name)
            end select
        end select
    contains
        subroutine compared(c)
            integer, intent(in) :: c
            call add(plain_name(nodes(c)%a), 'compare')
            call add(plain_name(nodes(c)%b), 'compare')
        end subroutine compared

        subroutine add(v, how)
            character(*), intent(in) :: v, how
            if (len(v) == 0) return
            if (index(names, ' '//v//':'//how//' ') > 0) return
            names = names//v//':'//how//' '
        end subroutine add
    end subroutine tested

    !> x without parentheses around it.
    integer function unparen(x) result(y)
        integer, intent(in) :: x
        y = x
        do while (y > 0)
            if (nodes(y)%kind /= N_UNARY .or. nodes(y)%op /= OP_PLUS .or. nodes(y)%ival /= 1) exit
            y = nodes(y)%a
        end do
    end function unparen

    !> The name of variable x (an N_NAME), or ''.
    function plain_name(x) result(v)
        integer, intent(in) :: x
        character(:), allocatable :: v
        integer :: y
        v = ''
        y = unparen(x)
        if (y <= 0) return
        if (nodes(y)%kind == N_NAME) v = nodes(y)%name
    end function plain_name

    !> The variable named by actual argument x (a name, a component's base,
    !> or a keyword argument's value), or ''.
    function arg_name(x) result(v)
        integer, intent(in) :: x
        character(:), allocatable :: v
        integer :: y
        v = ''
        y = x
        if (y <= 0) return
        if (nodes(y)%kind == N_KWARG) y = nodes(y)%a
        if (y <= 0) return
        if (nodes(y)%kind == N_NAME) v = nodes(y)%name
    end function arg_name

    !> Whether e refers to variable v other than as the argument of an
    !> inquiry (ALLOCATED, ASSOCIATED, PRESENT) or as a whole actual argument
    !> of a procedure of the program (which may take it as OPTIONAL, or
    !> ALLOCATABLE).
    recursive logical function uses_name(e, v) result(yes)
        integer, intent(in) :: e
        character(*), intent(in) :: v
        integer :: i, x
        yes = .false.
        if (e <= 0) return
        select case (nodes(e)%kind)
        case (N_NAME)
            yes = nodes(e)%name == v
            return
        case (N_CALL)
            select case (nodes(e)%name)
            case ('allocated', 'associated', 'present')
                return
            end select
            if (nodes(e)%name == v) then
                yes = .true.
                return
            end if
            do i = 1, nkids(e)
                x = kid(e, i)
                if (.not. is_intrinsic(nodes(e)%name) .and. arg_name(x) == v) cycle
                if (uses_name(x, v)) then
                    yes = .true.
                    return
                end if
            end do
            return
        end select
        yes = uses_name(nodes(e)%a, v) .or. uses_name(nodes(e)%b, v) .or. uses_name(cfield(e), v) .or. &
              uses_name(dfield(e), v)
        if (yes) return
        do i = 1, nkids(e)
            if (uses_name(kid(e, i), v)) then
                yes = .true.
                return
            end if
        end do
    end function uses_name

    !> Whether e has v in a subscript (or substring bound) of an array
    !> element: in the arguments of a reference that is not to an intrinsic
    !> or to a function of the program.
    recursive logical function in_subscript(e, v) result(yes)
        integer, intent(in) :: e
        character(*), intent(in) :: v
        integer :: i
        yes = .false.
        if (e <= 0) return
        select case (nodes(e)%kind)
        case (N_CALL)
            if (.not. is_intrinsic(nodes(e)%name) .and. proc_named(nodes(e)%name) == 0) then
                do i = 1, nkids(e)
                    if (mentions(kid(e, i), v)) then
                        yes = .true.
                        return
                    end if
                end do
            end if
        case (N_SUBSTR)
            if (mentions(nodes(e)%b, v)) then
                yes = .true.
                return
            end if
        case (N_COMPONENT)
            do i = 1, nkids(e)
                if (mentions(kid(e, i), v)) then
                    yes = .true.
                    return
                end if
            end do
        end select
        yes = in_subscript(nodes(e)%a, v) .or. in_subscript(nodes(e)%b, v) .or. in_subscript(cfield(e), v) .or. &
              in_subscript(dfield(e), v)
        if (yes) return
        do i = 1, nkids(e)
            if (in_subscript(kid(e, i), v)) then
                yes = .true.
                return
            end if
        end do
    end function in_subscript

    !> Whether e divides by an expression that has v in it (/, MOD, MODULO).
    recursive logical function in_divisor(e, v) result(yes)
        integer, intent(in) :: e
        character(*), intent(in) :: v
        integer :: i
        yes = .false.
        if (e <= 0) return
        if (nodes(e)%kind == N_BINARY .and. nodes(e)%op == OP_DIV) then
            if (mentions(nodes(e)%b, v)) then
                yes = .true.
                return
            end if
        end if
        if (nodes(e)%kind == N_CALL .and. nkids(e) == 2) then
            if (nodes(e)%name == 'mod' .or. nodes(e)%name == 'modulo') then
                if (mentions(kid(e, 2), v)) then
                    yes = .true.
                    return
                end if
            end if
        end if
        yes = in_divisor(nodes(e)%a, v) .or. in_divisor(nodes(e)%b, v) .or. in_divisor(cfield(e), v) .or. &
              in_divisor(dfield(e), v)
        if (yes) return
        do i = 1, nkids(e)
            if (in_divisor(kid(e, i), v)) then
                yes = .true.
                return
            end if
        end do
    end function in_divisor

    !> Whether name v appears in e.
    recursive logical function mentions(e, v) result(yes)
        integer, intent(in) :: e
        character(*), intent(in) :: v
        integer :: i
        yes = .false.
        if (e <= 0) return
        if (nodes(e)%kind == N_NAME .and. nodes(e)%name == v) then
            yes = .true.
            return
        end if
        yes = mentions(nodes(e)%a, v) .or. mentions(nodes(e)%b, v) .or. mentions(cfield(e), v) .or. &
              mentions(dfield(e), v)
        if (yes) return
        do i = 1, nkids(e)
            if (mentions(kid(e, i), v)) then
                yes = .true.
                return
            end if
        end do
    end function mentions

    !> Whether name is a standard intrinsic function's (not a procedure of
    !> the program of that name).
    logical function is_intrinsic(name)
        character(*), intent(in) :: name
        is_intrinsic = .false.
        if (index(STANDARD_FUNCTIONS, ' '//name//' ') == 0) return
        is_intrinsic = proc_named(name) == 0
    end function is_intrinsic

    !> The procedure of the file named name, or 0 (also where there are
    !> several, as in different modules).
    integer function proc_named(name) result(f)
        character(*), intent(in) :: name
        integer :: i
        f = 0
        do i = 1, nprocs
            if (nodes(procs(i))%name /= name) cycle
            if (f /= 0) then
                f = -1
                return
            end if
            f = procs(i)
        end do
    end function proc_named

    function upper(s) result(u)
        character(*), intent(in) :: s
        character(len(s)) :: u
        integer :: i
        u = s
        do i = 1, len(s)
            if (s(i:i) >= 'a' .and. s(i:i) <= 'z') u(i:i) = achar(iachar(s(i:i)) - 32)
        end do
    end function upper

    ! ------------------------------------------------------- the flow

    !> -Wmaybe-uninitialized and -Wintent-out-unset for unit u, a procedure
    !> or the main program: the states of its variables along its statements.
    !> A branch to a label (GO TO, computed GO TO, an arithmetic IF, END=,
    !> ERR=, EOR=) carries its state to the labeled statement; with such
    !> branches, the unit is passed through until the states at its labels no
    !> longer change (a branch back is a loop), then once more to report.
    !> The variables are the unit's own (not its BLOCKs'), of intrinsic type,
    !> with no initial value and none of the attributes that let others set
    !> them (SAVE, POINTER, TARGET, ALLOCATABLE, VOLATILE), in no COMMON,
    !> EQUIVALENCE, NAMELIST or DATA, and not referred to by an internal
    !> procedure or as the selector of an ASSOCIATE; and its non-OPTIONAL
    !> INTENT(OUT) dummies and function result, of intrinsic type.
    subroutine flow_unit(u)
        integer, intent(in) :: u
        type(flow_t) :: st
        integer :: v, pass, before
        logical :: any_set, same
        type(flow_t), allocatable :: seen(:)
        unit_node = u
        call find_vars(u)
        if (nv == 0) return
        at_exits = dead()
        call find_fact_names(u)
        if (.not. allocated(targets)) allocate (targets(16))
        nlab = 0
        if (.not. allocated(lab_num)) allocate (lab_num(16), lab_st(16))
        if (branches(u)) then
            do pass = 1, 50
                quiet = .true.
                before = nlab
                seen = lab_st(1:nlab)
                call walk_unit()
                same = nlab == before
                if (same) then
                    do v = 1, nlab
                        if (.not. same_state(seen(v), lab_st(v))) same = .false.
                    end do
                end if
                if (same) exit
            end do
        end if
        quiet = .false.
        call walk_unit()
        if (warning_on(W_INTENT_OUT_UNSET) .and. at_exits%live) then
            do v = 1, nv
                if (.not. (vars(v)%out .or. vars(v)%result)) cycle
                if (iand(at_exits%s(v), 1) == 0) cycle
                any_set = iand(at_exits%s(v), 2) /= 0
                if ((vars(v)%array .or. vars(v)%char) .and. any_set) cycle
                if (vars(v)%result) then
                    if (any_set) then
                        call warning(W_INTENT_OUT_UNSET, nodes(vars(v)%at)%line, nodes(vars(v)%at)%col, &
                                     'return value of function "'//nodes(u)%name//'" not set on every path')
                    else
                        call warning(W_INTENT_OUT_UNSET, nodes(vars(v)%at)%line, nodes(vars(v)%at)%col, &
                                     'return value of function "'//nodes(u)%name//'" not set')
                    end if
                else if (any_set) then
                    call warning(W_INTENT_OUT_UNSET, nodes(vars(v)%at)%line, nodes(vars(v)%at)%col, 'dummy argument "'// &
                                 vars(v)%name//'" is INTENT(OUT) but is not set on every path')
                else
                    call warning(W_INTENT_OUT_UNSET, nodes(vars(v)%at)%line, nodes(vars(v)%at)%col, 'dummy argument "'// &
                                 vars(v)%name//'" was declared INTENT(OUT) but was not set')
                end if
            end do
        end if
        deallocate (at_exits%s, at_exits%g, at_exits%f)
    contains
        !> One pass through the statements of u, from its start.
        recursive subroutine walk_unit()
            integer :: i
            st = dead()
            st%s = 1
            st%live = .true.
            ntargets = 0
            do i = 1, nkids(u)
                if (nodes(kid(u, i))%kind == N_CONTAINS) exit
                call statement(kid(u, i), st)
            end do
            call exit_here(st)
        end subroutine walk_unit
    end subroutine flow_unit

    !> Whether two states are the same.
    logical function same_state(a, b) result(yes)
        type(flow_t), intent(in) :: a, b
        yes = a%live .eqv. b%live
        if (.not. yes .or. .not. a%live) return
        yes = all(a%s == b%s) .and. all(a%g == b%g) .and. size(a%f) == size(b%f)
        if (yes) yes = all(a%f == b%f)
    end function same_state

    !> A branch to label num from state st: joined into the label's state.
    subroutine to_label(num, st)
        integer, intent(in) :: num
        type(flow_t), intent(in) :: st
        integer :: i
        integer, allocatable :: tn(:)
        type(flow_t), allocatable :: ts(:)
        do i = 1, nlab
            if (lab_num(i) == num) then
                call join_into(lab_st(i), st)
                return
            end if
        end do
        if (nlab == size(lab_num)) then
            allocate (tn(2*nlab), ts(2*nlab))
            tn(1:nlab) = lab_num(1:nlab)
            ts(1:nlab) = lab_st(1:nlab)
            call move_alloc(tn, lab_num)
            call move_alloc(ts, lab_st)
        end if
        nlab = nlab + 1
        lab_num(nlab) = num
        lab_st(nlab) = dead()
        call join_into(lab_st(nlab), st)
    end subroutine to_label

    !> The END=, ERR= and EOR= branches of READ or WRITE n, from the state
    !> before it (the items read are not set on them).
    subroutine io_branches(n, st)
        integer, intent(in) :: n
        type(flow_t), intent(in) :: st
        integer :: i
        if (nodes(n)%branches <= 0) return
        do i = 1, nkids(nodes(n)%branches)
            call to_label(int(nodes(kid(nodes(n)%branches, i))%ival), st)
        end do
    end subroutine io_branches

    !> Whether unit u branches by label: GO TO, an arithmetic IF, END=, ERR=
    !> or EOR= (not in its internal procedures).
    logical function branches(u) result(yes)
        integer, intent(in) :: u
        integer :: i
        yes = .false.
        do i = 1, nkids(u)
            if (nodes(kid(u, i))%kind == N_CONTAINS) exit
            if (has_branch(kid(u, i))) then
                yes = .true.
                return
            end if
        end do
    contains
        recursive logical function has_branch(n) result(b)
            integer, intent(in) :: n
            integer :: j
            b = .false.
            if (n <= 0) return
            select case (nodes(n)%kind)
            case (N_GOTO, N_ARITH_IF)
                b = .true.
                return
            case (N_KWARG)
                select case (nodes(n)%name)
                case ('err', 'end', 'eor')
                    b = .true.
                    return
                end select
            case (N_READ, N_PRINT)
                if (nodes(n)%branches /= 0) then
                    b = .true.
                    return
                end if
            end select
            b = has_branch(nodes(n)%a) .or. has_branch(nodes(n)%b) .or. has_branch(cfield(n)) .or. &
                has_branch(dfield(n))
            if (b) return
            do j = 1, nkids(n)
                if (has_branch(kid(n, j))) then
                    b = .true.
                    return
                end if
            end do
        end function has_branch
    end function branches

    !> The variables of unit u that the analysis follows (see flow_unit).
    subroutine find_vars(u)
        integer, intent(in) :: u
        character(:), allocatable :: excluded, dummies, rname
        integer :: i, j, s, e, bits
        logical :: is_dummy
        nv = 0
        if (.not. allocated(vars)) allocate (vars(32))
        ! Names others may set: in COMMON, EQUIVALENCE, NAMELIST, DATA, an
        ! ASSOCIATE's selectors, a BLOCK's declarations (which hide the
        ! unit's), the internal procedures.
        excluded = ' '
        do i = 1, nkids(u)
            s = kid(u, i)
            select case (nodes(s)%kind)
            case (N_COMMON, N_EQUIV, N_NAMELIST, N_DATA, N_CONTAINS)
                call all_names(s, excluded)
            case (N_ASSIGN)
                if (stmt_function(s, u)) call all_names(s, excluded)
            case default
                call hidden(s, excluded)
            end select
        end do
        dummies = ' '
        if (nodes(u)%kind == N_FUNCTION) then
            if (nodes(u)%a > 0) then
                do i = 1, nkids(nodes(u)%a)
                    dummies = dummies//nodes(kid(nodes(u)%a, i))%name//' '
                end do
            end if
        end if
        rname = ''
        if (nodes(u)%kind == N_FUNCTION .and. nodes(u)%op /= 1) then
            rname = nodes(u)%name
            if (nodes(u)%b > 0) rname = nodes(nodes(u)%b)%name
        end if
        do i = 1, nkids(u)
            s = kid(u, i)
            if (nodes(s)%kind /= N_DECL) cycle
            select case (nodes(s)%op)
            case (BASE_INTEGER, BASE_REAL, BASE_LOGICAL, BASE_DOUBLE, BASE_CHARACTER, BASE_COMPLEX, BASE_DCOMPLEX)
            case default
                cycle
            end select
            bits = int(nodes(s)%ival)
            if (iand(bits, DECL_PARAMETER + DECL_ALLOCATABLE + DECL_SAVE + DECL_EXTERNAL + DECL_POINTER + &
                     DECL_TARGET + DECL_VOLATILE) /= 0) cycle
            do j = 1, nkids(s)
                e = kid(s, j)
                if (nodes(e)%kind /= N_ENTITY) cycle
                if (nodes(e)%a /= 0) cycle
                if (index(excluded, ' '//nodes(e)%name//' ') > 0) cycle
                is_dummy = index(dummies, ' '//nodes(e)%name//' ') > 0
                if (is_dummy) then
                    if (iand(bits, DECL_INTENT_OUT) == 0 .or. iand(bits, DECL_OPTIONAL) /= 0) cycle
                end if
                if (zero_size(s, e)) cycle
                call add_var(nodes(e)%name, e)
                vars(nv)%array = nodes(s)%b /= 0 .or. nodes(e)%b /= 0
                vars(nv)%char = nodes(s)%op == BASE_CHARACTER
                vars(nv)%out = is_dummy
                vars(nv)%result = nodes(e)%name == rname
            end do
        end do
        ! A result typed only in the FUNCTION statement.
        if (len(rname) > 0) then
            if (nodes(u)%c /= 0 .and. find_var(rname) == 0 .and. index(excluded, ' '//rname//' ') == 0) then
                select case (nodes(u)%c)
                case (BASE_INTEGER, BASE_REAL, BASE_LOGICAL, BASE_DOUBLE, BASE_CHARACTER, BASE_COMPLEX, &
                      BASE_DCOMPLEX)
                    if (.not. declared(u, rname)) then
                        call add_var(rname, u)
                        vars(nv)%result = .true.
                        vars(nv)%char = nodes(u)%c == BASE_CHARACTER
                    end if
                end select
            end if
        end if
    end subroutine find_vars

    !> Whether assignment s of unit u is the definition of a statement
    !> function, f(x, y) = expression: its target names no array of the unit,
    !> and its arguments are names.
    logical function stmt_function(s, u) result(yes)
        integer, intent(in) :: s, u
        integer :: x, i, j, d
        yes = .false.
        x = nodes(s)%a
        if (x <= 0) return
        if (nodes(x)%kind /= N_CALL) return
        do i = 1, nkids(x)
            if (nodes(kid(x, i))%kind /= N_NAME) return
        end do
        do i = 1, nkids(u)
            d = kid(u, i)
            if (nodes(d)%kind /= N_DECL) cycle
            do j = 1, nkids(d)
                if (nodes(kid(d, j))%name /= nodes(x)%name) cycle
                if (nodes(d)%b /= 0 .or. nodes(kid(d, j))%b /= 0) return
            end do
        end do
        yes = .true.
    end function stmt_function

    !> Whether entity e of declaration s is an array of size zero by
    !> literal bounds, as a(0) or a(1:0): it has no element to set.
    logical function zero_size(s, e)
        integer, intent(in) :: s, e
        integer :: sh, j, b
        integer(i8) :: lo, hi
        logical :: ok1, ok2
        zero_size = .false.
        sh = nodes(s)%b
        if (nodes(e)%b /= 0) sh = nodes(e)%b
        if (sh <= 0) return
        do j = 1, nkids(sh)
            b = kid(sh, j)
            if (nodes(b)%kind == N_RANGE) then
                call int_value(nodes(b)%a, lo, ok1)
                call int_value(nodes(b)%b, hi, ok2)
            else
                lo = 1
                ok1 = .true.
                call int_value(b, hi, ok2)
            end if
            if (ok1 .and. ok2 .and. hi < lo) zero_size = .true.
        end do
    end function zero_size

    !> Whether name is declared by a declaration statement of unit u (with
    !> attributes the analysis left out).
    logical function declared(u, name)
        integer, intent(in) :: u
        character(*), intent(in) :: name
        integer :: i, j, s
        declared = .false.
        do i = 1, nkids(u)
            s = kid(u, i)
            if (nodes(s)%kind /= N_DECL) cycle
            do j = 1, nkids(s)
                if (nodes(kid(s, j))%name == name) declared = .true.
            end do
        end do
    end function declared

    subroutine add_var(name, at)
        character(*), intent(in) :: name
        integer, intent(in) :: at
        type(var_t), allocatable :: tmp(:)
        if (nv == size(vars)) then
            allocate (tmp(2*nv))
            tmp(1:nv) = vars(1:nv)
            call move_alloc(tmp, vars)
        end if
        nv = nv + 1
        vars(nv) = var_t()
        vars(nv)%name = name
        vars(nv)%at = at
    end subroutine add_var

    !> The variable named name, or 0.
    integer function find_var(name) result(v)
        character(*), intent(in) :: name
        do v = 1, nv
            if (vars(v)%name == name) return
        end do
        v = 0
    end function find_var

    !> The names under n, added to set.
    recursive subroutine all_names(n, set)
        integer, intent(in) :: n
        character(:), allocatable, intent(inout) :: set
        integer :: i
        if (n <= 0) return
        if (len(nodes(n)%name) > 0) then
            if (index(set, ' '//nodes(n)%name//' ') == 0) set = set//nodes(n)%name//' '
        end if
        call all_names(nodes(n)%a, set)
        call all_names(nodes(n)%b, set)
        call all_names(cfield(n), set)
        call all_names(dfield(n), set)
        do i = 1, nkids(n)
            call all_names(kid(n, i), set)
        end do
    end subroutine all_names

    !> The names under statement n that a construct makes others' or binds:
    !> the selectors and associate names of ASSOCIATE, SELECT TYPE and SELECT
    !> RANK, and the entities a BLOCK declares.
    recursive subroutine hidden(n, set)
        integer, intent(in) :: n
        character(:), allocatable, intent(inout) :: set
        integer :: i, x
        if (n <= 0) return
        select case (nodes(n)%kind)
        case (N_ASSOCIATE)
            call all_names(nodes(n)%a, set)
        case (N_SELECT_TYPE, N_SELECT_RANK)
            call all_names(nodes(n)%a, set)
            call all_names(cfield(n), set)
        case (N_BLOCK)
            do i = 1, nkids(n)
                x = kid(n, i)
                if (nodes(x)%kind == N_DECL) call all_names(x, set)
            end do
        end select
        do i = 1, nkids(n)
            call hidden(kid(n, i), set)
        end do
    end subroutine hidden

    !> The state at an exit of the unit (RETURN, its end), for
    !> -Wintent-out-unset.
    subroutine exit_here(st)
        type(flow_t), intent(in) :: st
        if (quiet) return
        call join_into(at_exits, st)
    end subroutine exit_here

    !> a joined with b, into a.
    subroutine join_into(a, b)
        type(flow_t), intent(inout) :: a
        type(flow_t), intent(in) :: b
        integer :: v, i, m
        integer, allocatable :: both(:)
        integer :: g(MAXG), n, k
        logical :: ua, ub
        if (.not. b%live) return
        if (.not. allocated(a%s)) then
            a = b
            return
        end if
        if (.not. a%live) then
            a = b
            return
        end if
        allocate (both(size(a%f)))
        m = 0
        do i = 1, size(a%f)
            if (any(b%f == a%f(i))) then
                m = m + 1
                both(m) = a%f(i)
            end if
        end do
        ! (The facts true where v is unset: those of the side that has v
        ! unset, its guards and facts; where both have, those common to
        ! both. Kept: those not in the facts of the join.)
        do v = 1, nv
            ua = iand(a%s(v), 1) /= 0
            ub = iand(b%s(v), 1) /= 0
            if (ua .and. ub) then
                g = 0
                n = 0
                do i = 1, MAXG + size(a%f)
                    if (i <= MAXG) then
                        k = a%g(i, v)
                    else
                        k = a%f(i - MAXG)
                    end if
                    if (k == 0 .or. n == MAXG) cycle
                    if (.not. (any(b%g(:, v) == k) .or. any(b%f == k))) cycle
                    if (any(both(1:m) == k) .or. any(g(1:n) == k)) cycle
                    n = n + 1
                    g(n) = k
                end do
                a%g(:, v) = g
            else if (ua) then
                call guards_of((a%g(:, v)), a%f, a%g(:, v))
            else if (ub) then
                call guards_of(b%g(:, v), b%f, a%g(:, v))
            else
                a%g(:, v) = 0
            end if
        end do
        a%f = both(1:m)
        a%s = ior(a%s, b%s)
    contains
        !> The guards gs and the facts fs of one side, those not in both,
        !> into r (the latest where there are too many).
        subroutine guards_of(gs, fs, r)
            integer, intent(in) :: gs(:), fs(:)
            integer, intent(out) :: r(:)
            integer :: x, c, q
            integer :: w(MAXG)
            w = gs
            r = 0
            c = 0
            do x = 1, MAXG
                if (w(x) == 0 .or. any(both(1:m) == w(x))) cycle
                c = c + 1
                r(c) = w(x)
            end do
            do x = size(fs), 1, -1
                q = fs(x)
                if (c == MAXG) exit
                if (any(both(1:m) == q) .or. any(r(1:c) == q)) cycle
                c = c + 1
                r(c) = q
            end do
        end subroutine guards_of
    end subroutine join_into

    !> A state no path reaches.
    function dead() result(st)
        type(flow_t) :: st
        allocate (st%s(nv), st%g(MAXG, nv), st%f(0))
        st%s = 0
        st%g = 0
        st%live = .false.
    end function dead

    !> Statement n, from state st.
    recursive subroutine statement(n, st)
        integer, intent(in) :: n
        type(flow_t), intent(inout) :: st
        integer :: i, x, v
        type(flow_t) :: before, after
        logical :: has_else
        integer :: lbl, err_label
        if (n <= 0) return
        err_label = 0
        ! (A labeled statement: also reached by the branches to it.)
        if (nodes(n)%label /= 0) then
            do i = 1, nlab
                if (lab_num(i) == nodes(n)%label) call join_into(st, lab_st(i))
            end do
        end if
        select case (nodes(n)%kind)
        case (N_DECL, N_IMPLICIT_NONE, N_USE, N_ACCESS, N_TYPEDEF, N_INTERFACE, N_DATA, N_NAMELIST, N_EQUIV, &
              N_COMMON, N_CONTINUE, N_ENUM_TYPE, N_ATTR, N_CONTAINS)
        case (N_ASSIGN)
            if (stmt_function(n, unit_node)) return
            call uses(nodes(n)%b, st)
            call define(nodes(n)%a, st)
        case (N_PTR_ASSIGN, N_NULLIFY)
        case (N_CALL_STMT)
            ! (A type-bound procedure's binding names none of the file's
            ! procedures: its arguments may be set.)
            if (nodes(n)%a > 0) then
                call call_args(n, '', st)
                call uses(nodes(n)%a, st)
            else
                call call_args(n, nodes(n)%name, st)
            end if
        case (N_PRINT)
            call uses(nodes(n)%a, st)
            ! (An internal WRITE sets its unit.)
            if (nodes(n)%b > 0) then
                if (is_designator(nodes(n)%b) .and. nodes(n)%name /= 'read') then
                    call define(nodes(n)%b, st)
                else
                    call uses(nodes(n)%b, st)
                end if
            end if
            call uses(dfield(n), st)
            do i = 1, nkids(n)
                call uses(kid(n, i), st)
            end do
            call define(cfield(n), st)
            call define(nodes(n)%op, st)
            call io_branches(n, st)
        case (N_READ)
            call uses(nodes(n)%a, st)
            call uses(nodes(n)%b, st)
            call uses(dfield(n), st)
            ! (IOSTAT= and IOMSG= are set also on the END=, ERR= and EOR=
            ! branches; the items read are not.)
            call define(cfield(n), st)
            call define(nodes(n)%op, st)
            call io_branches(n, st)
            do i = 1, nkids(n)
                call define(kid(n, i), st)
            end do
            call define(int(nodes(n)%ival), st)
        case (N_IOCTL, N_ALLOCATE, N_DEALLOCATE, N_SYNC, N_LOCK, N_EVENT)
            do i = 1, nkids(n)
                x = kid(n, i)
                if (nodes(x)%kind == N_KWARG) then
                    if (nodes(x)%name == 'err' .and. nodes(x)%a > 0) then
                        ! (ERR=, a label, taken once IOSTAT= and the other
                        ! specifiers are set: below.)
                        if (nodes(nodes(x)%a)%kind == N_INT) then
                            read (nodes(nodes(x)%a)%name, *, iostat=lbl) v
                            if (lbl == 0) err_label = v
                        end if
                    else if (sets_specifier(nodes(n), nodes(x)%name)) then
                        call define(nodes(x)%a, st)
                    else
                        call uses(nodes(x)%a, st)
                    end if
                else if (nodes(n)%kind == N_ALLOCATE .or. nodes(n)%kind == N_DEALLOCATE) then
                    call subscripts(x, st)
                else
                    call uses(x, st)
                end if
            end do
            if (nodes(n)%kind /= N_IOCTL) call uses(nodes(n)%a, st)
            if (err_label /= 0) call to_label(err_label, st)
        case (N_IF)
            before = st
            after = dead()
            has_else = .false.
            do i = 1, nkids(n)
                x = kid(n, i)
                if (nodes(x)%a == 0) has_else = .true.
                call uses(nodes(x)%a, before)
                call side_effects(nodes(x)%a, before)
                st = before
                if (nodes(x)%a > 0) call assume(nodes(x)%a, .true., st)
                call body(x, st)
                call join_into(after, st)
                if (nodes(x)%a > 0) call assume(nodes(x)%a, .false., before)
            end do
            if (.not. has_else) call join_into(after, before)
            st = after
        case (N_SELECT, N_SELECT_TYPE, N_SELECT_RANK)
            call uses(nodes(n)%a, st)
            call side_effects(nodes(n)%a, st)
            before = st
            after = dead()
            has_else = .false.
            do i = 1, nkids(n)
                x = kid(n, i)
                if (nodes(x)%kind == N_CASE) then
                    if (nodes(x)%ival == 1) has_else = .true.
                    if (i == 1 .and. nodes(n)%kind == N_SELECT) has_else = has_else .or. all_integers(n)
                    if (nodes(n)%kind == N_SELECT) call uses(nodes(x)%a, before)
                else if (nodes(x)%kind == N_TYPE_GUARD) then
                    if (nodes(x)%op == 3) has_else = .true.
                end if
                st = before
                call body(x, st)
                call join_into(after, st)
            end do
            if (.not. has_else) call join_into(after, before)
            st = after
        case (N_DO, N_DO_WHILE, N_DO_FOREVER, N_DO_CONCURRENT, N_FORALL)
            call loop(n, st)
        case (N_WHERE)
            do i = 1, nkids(n)
                x = kid(n, i)
                call uses(nodes(x)%a, st)
                call body(x, st)
            end do
        case (N_BLOCK, N_ASSOCIATE)
            if (nodes(n)%kind == N_ASSOCIATE) then
                if (nodes(n)%a > 0) then
                    do i = 1, nkids(nodes(n)%a)
                        x = kid(nodes(n)%a, i)
                        if (nodes(x)%kind == N_KWARG) call uses(nodes(x)%a, st)
                    end do
                end if
            end if
            call push_target(nodes(n)%name, .false.)
            call body(n, st)
            call join_into(st, targets(ntargets)%exits)
            ntargets = ntargets - 1
        case (N_EXIT, N_CYCLE)
            x = find_target(nodes(n)%name)
            if (x > 0) then
                if (nodes(n)%kind == N_EXIT) then
                    call join_into(targets(x)%exits, st)
                else
                    call join_into(targets(x)%cycles, st)
                end if
            end if
            st = dead()
        case (N_GOTO)
            if (nodes(n)%op == 1) then
                ! (Computed GO TO: to one of its labels, or on.)
                call uses(nodes(n)%a, st)
                call side_effects(nodes(n)%a, st)
                do i = 1, nkids(n)
                    call to_label(int(nodes(kid(n, i))%ival), st)
                end do
            else
                call to_label(int(nodes(n)%ival), st)
                st = dead()
            end if
        case (N_ARITH_IF)
            call uses(nodes(n)%a, st)
            call side_effects(nodes(n)%a, st)
            do i = 1, nkids(n)
                call to_label(int(nodes(kid(n, i))%ival), st)
            end do
            st = dead()
        case (N_RETURN)
            call exit_here(st)
            st = dead()
        case (N_STOP)
            call uses(nodes(n)%a, st)
            st = dead()
        case default
            ! (A statement the analysis does not know: what it names is set.)
            do v = 1, nv
                if (mentions(n, vars(v)%name)) st%s(v) = 2
            end do
        end select
        call effects(n, st)
    end subroutine statement

    !> Whether the cases of SELECT CASE n, of INTEGER literals and ranges,
    !> cover every INTEGER, as (:-1), (0), (1:) do: one is always taken.
    logical function all_integers(n) result(yes)
        integer, intent(in) :: n
        integer(i8) :: lo(64), hi(64), v, w, reach
        integer :: i, j, k, m, x, c
        logical :: ok, low, moved
        yes = .false.
        m = 0
        low = .false.
        do i = 1, nkids(n)
            c = kid(n, i)
            if (nodes(c)%kind /= N_CASE .or. nodes(c)%a <= 0) return
            do j = 1, nkids(nodes(c)%a)
                x = kid(nodes(c)%a, j)
                if (m == size(lo)) return
                m = m + 1
                if (nodes(x)%kind == N_RANGE) then
                    lo(m) = -huge(v)
                    hi(m) = huge(v)
                    if (nodes(x)%a > 0) then
                        call int_value(nodes(x)%a, lo(m), ok)
                        if (.not. ok) return
                    end if
                    if (nodes(x)%b > 0) then
                        call int_value(nodes(x)%b, hi(m), ok)
                        if (.not. ok) return
                    end if
                else
                    call int_value(x, v, ok)
                    if (.not. ok) return
                    lo(m) = v
                    hi(m) = v
                end if
                if (lo(m) == -huge(v)) low = .true.
            end do
        end do
        if (.not. low) return
        ! From the lowest, extended by each range that starts at or before
        ! one past its end, until none does.
        reach = -huge(v)
        do i = 1, m
            if (lo(i) == -huge(v)) reach = max(reach, hi(i))
        end do
        do
            if (reach == huge(v)) exit
            moved = .false.
            do k = 1, m
                w = reach + 1
                if (lo(k) <= w .and. hi(k) > reach) then
                    reach = hi(k)
                    moved = .true.
                end if
            end do
            if (.not. moved) return
        end do
        yes = .true.
    end function all_integers

    !> The statements that are the kids of n, from state st.
    recursive subroutine body(n, st)
        integer, intent(in) :: n
        type(flow_t), intent(inout) :: st
        integer :: i
        do i = 1, nkids(n)
            call statement(kid(n, i), st)
        end do
    end subroutine body

    subroutine push_target(name, is_loop)
        character(*), intent(in) :: name
        logical, intent(in) :: is_loop
        type(target_t), allocatable :: tmp(:)
        if (ntargets == size(targets)) then
            allocate (tmp(2*ntargets))
            tmp(1:ntargets) = targets(1:ntargets)
            call move_alloc(tmp, targets)
        end if
        ntargets = ntargets + 1
        targets(ntargets)%name = name
        targets(ntargets)%loop = is_loop
        targets(ntargets)%exits = dead()
        targets(ntargets)%cycles = dead()
    end subroutine push_target

    !> The construct an EXIT (or CYCLE) named name leaves: the innermost loop
    !> without a name.
    integer function find_target(name) result(t)
        character(*), intent(in) :: name
        do t = ntargets, 1, -1
            if (len(name) > 0) then
                if (targets(t)%name == name) return
            else if (targets(t)%loop) then
                return
            end if
        end do
        t = 0
    end function find_target

    !> A loop n (DO, DO WHILE, DO, DO CONCURRENT, FORALL) from state st: its
    !> body passed through until the state at its start no longer changes,
    !> then once more to report.
    recursive subroutine loop(n, st)
        integer, intent(in) :: n
        type(flow_t), intent(inout) :: st
        type(flow_t) :: entry, start, s, back, after
        integer :: i, x, pass
        logical :: once, saved_quiet
        ! The header: DO's limits; FORALL's and DO CONCURRENT's index ranges
        ! and mask.
        select case (nodes(n)%kind)
        case (N_DO)
            call uses(nodes(n)%b, st)
            call uses(cfield(n), st)
            call uses(dfield(n), st)
            call side_effects(nodes(n)%b, st)
            call side_effects(cfield(n), st)
            call side_effects(dfield(n), st)
        case (N_DO_CONCURRENT, N_FORALL)
            if (nodes(n)%a > 0) then
                do i = 1, nkids(nodes(n)%a)
                    x = kid(nodes(n)%a, i)
                    call uses(nodes(x)%a, st)
                    call uses(nodes(x)%b, st)
                    call uses(cfield(x), st)
                end do
            end if
        end select
        ! (The facts of what the loop changes are not known in it, so that
        ! those left hold on every pass.)
        if (nfacts > 0 .and. has_facts(st)) then
            i = changes_of(n)
            call forget(changes(i)%s, st)
        end if
        entry = st
        once = nodes(n)%kind == N_DO_FOREVER .or. runs_once(n)
        start = entry
        saved_quiet = quiet
        do pass = 1, 20
            quiet = .true.
            s = start
            call one_pass(s, back, after)
            ! (Joined into the state at the start, which only grows: the
            ! passes end.)
            call join_into(back, start)
            if (same_state(back, start)) exit
            start = back
        end do
        quiet = saved_quiet
        s = start
        call one_pass(s, back, after)
        st = after
    contains
        !> One pass of the body from s: back = the state at its end (and at
        !> its CYCLEs), after = the state after the loop.
        recursive subroutine one_pass(s, back, after)
            type(flow_t), intent(inout) :: s
            type(flow_t), intent(out) :: back, after
            type(flow_t) :: top
            integer :: dv
            top = s
            if (nodes(n)%kind == N_DO_WHILE) then
                call uses(nodes(n)%a, s)
                call side_effects(nodes(n)%a, s)
            end if
            if (nodes(n)%kind == N_DO .or. nodes(n)%kind == N_DO_CONCURRENT .or. nodes(n)%kind == N_FORALL) then
                ! (The DO variable, or the indexes, set.)
                if (nodes(n)%kind == N_DO) then
                    dv = find_var(plain_name(nodes(n)%a))
                    if (dv > 0) s%s(dv) = 2
                    call forget(' '//plain_name(nodes(n)%a)//' ', s)
                else if (nodes(n)%a > 0) then
                    do i = 1, nkids(nodes(n)%a)
                        dv = find_var(nodes(kid(nodes(n)%a, i))%name)
                        if (dv > 0) s%s(dv) = 2
                        call forget(' '//nodes(kid(nodes(n)%a, i))%name//' ', s)
                    end do
                end if
                if (nodes(n)%b > 0 .and. nodes(n)%kind /= N_DO) call uses(nodes(n)%b, s)
            end if
            call push_target(nodes(n)%name, .true.)
            call body(n, s)
            back = s
            call join_into(back, targets(ntargets)%cycles)
            ! After the loop: from its exits; at the end of its iterations
            ! (not for DO with no end); with no iteration, unless it runs
            ! once at least.
            after = targets(ntargets)%exits
            if (nodes(n)%kind /= N_DO_FOREVER) call join_into(after, back)
            if (nodes(n)%kind == N_DO_WHILE) call join_into(after, top)
            if (.not. once .and. nodes(n)%kind /= N_DO_WHILE) call join_into(after, entry)
            ntargets = ntargets - 1
            ! (The DO variable is set after the loop, even with no iteration.)
            if (nodes(n)%kind == N_DO) then
                dv = find_var(plain_name(nodes(n)%a))
                if (dv > 0 .and. after%live) after%s(dv) = 2
                call forget(' '//plain_name(nodes(n)%a)//' ', after)
            end if
        end subroutine one_pass
    end subroutine loop

    ! ------------------------------------------------ conditions followed

    !> The names conditions may refer to in unit u (see fact_locals), and
    !> its arrays; no conditions yet.
    subroutine find_fact_names(u)
        integer, intent(in) :: u
        character(:), allocatable :: excluded
        integer :: i, j, s, e, bits
        nfacts = 0
        if (.not. allocated(facts)) allocate (facts(32), cached(64))
        if (allocated(fact_cache)) then
            fact_cache(cached(1:ncached)) = 0
            if (size(fact_cache) < size(nodes)) deallocate (fact_cache)
        end if
        if (.not. allocated(fact_cache)) then
            allocate (fact_cache(size(nodes)))
            fact_cache = 0
        end if
        ncached = 0
        if (allocated(change_slot)) then
            do i = 1, nchanges
                change_slot(changes(i)%node) = 0
            end do
            if (size(change_slot) < size(nodes)) deallocate (change_slot, changes)
        end if
        if (.not. allocated(change_slot)) then
            allocate (change_slot(size(nodes)), changes(64))
            change_slot = 0
        end if
        nchanges = 0
        excluded = ' '
        implicit_locals = hosted == 0
        do i = 1, nkids(u)
            s = kid(u, i)
            select case (nodes(s)%kind)
            case (N_COMMON, N_EQUIV, N_NAMELIST, N_CONTAINS)
                call all_names(s, excluded)
            case (N_USE)
                implicit_locals = .false.
            case (N_ASSIGN)
                if (stmt_function(s, u)) call all_names(s, excluded)
            case default
                call hidden(s, excluded)
            end select
        end do
        fact_locals = ' '
        fact_arrays = ' '
        if (nodes(u)%kind == N_FUNCTION .and. nodes(u)%a > 0) then
            do i = 1, nkids(nodes(u)%a)
                fact_locals = fact_locals//nodes(kid(nodes(u)%a, i))%name//' '
            end do
        end if
        do i = 1, nkids(u)
            s = kid(u, i)
            if (nodes(s)%kind /= N_DECL) cycle
            bits = int(nodes(s)%ival)
            do j = 1, nkids(s)
                e = kid(s, j)
                if (nodes(e)%kind /= N_ENTITY) cycle
                if (iand(bits, DECL_POINTER + DECL_TARGET + DECL_VOLATILE + DECL_EXTERNAL) /= 0 .or. &
                    index(excluded, ' '//nodes(e)%name//' ') > 0) then
                    ! (Not a name conditions may refer to, even a dummy.)
                    call drop_word(fact_locals, nodes(e)%name)
                    excluded = excluded//nodes(e)%name//' '
                    cycle
                end if
                if (index(fact_locals, ' '//nodes(e)%name//' ') == 0) &
                    fact_locals = fact_locals//nodes(e)%name//' '
                if (nodes(s)%b /= 0 .or. nodes(e)%b /= 0) fact_arrays = fact_arrays//nodes(e)%name//' '
            end do
        end do
        if (implicit_locals) fact_arrays = fact_arrays//'|'//excluded
        ! (The conditions of the unit's IFs, known before the walk, for
        ! the constants a name == constant rules out.)
        do i = 1, nkids(u)
            if (nodes(kid(u, i))%kind == N_CONTAINS) exit
            call conditions(kid(u, i))
        end do
    contains
        recursive subroutine conditions(n)
            integer, intent(in) :: n
            integer :: m, k
            if (n <= 0) return
            select case (nodes(n)%kind)
            case (N_IF)
                do m = 1, nkids(n)
                    if (nodes(kid(n, m))%a > 0) k = cached_fact(nodes(kid(n, m))%a)
                    call conditions(kid(n, m))
                end do
            case (N_ARM, N_CASE, N_TYPE_GUARD, N_SELECT, N_SELECT_TYPE, N_SELECT_RANK, N_DO, N_DO_WHILE, &
                  N_DO_FOREVER, N_DO_CONCURRENT, N_FORALL, N_WHERE, N_BLOCK, N_ASSOCIATE)
                do m = 1, nkids(n)
                    call conditions(kid(n, m))
                end do
            end select
        end subroutine conditions
        subroutine drop_word(set, w)
            character(:), allocatable, intent(inout) :: set
            character(*), intent(in) :: w
            integer :: k
            k = index(set, ' '//w//' ')
            if (k > 0) set = set(1:k)//set(k+len(w)+2:)
        end subroutine drop_word
    end subroutine find_fact_names

    !> Whether a condition may refer to name.
    logical function fact_name(name) result(yes)
        character(*), intent(in) :: name
        integer :: bar
        yes = index(fact_locals, ' '//name//' ') > 0
        if (yes .or. .not. implicit_locals) return
        ! (An undeclared name of an external procedure: a local variable,
        ! unless excluded, after the bar of fact_arrays.)
        bar = index(fact_arrays, '|')
        yes = index(fact_arrays(bar:), ' '//name//' ') == 0
    end function fact_name

    !> Whether N_CALL e names an array of the unit (not a function).
    logical function array_ref(e)
        integer, intent(in) :: e
        integer :: bar
        bar = index(fact_arrays, '|')
        if (bar == 0) bar = len(fact_arrays) + 1
        array_ref = index(fact_arrays(1:bar-1), ' '//nodes(e)%name//' ') > 0
    end function array_ref

    !> fact_of(x), found once per node.
    integer function cached_fact(x) result(k)
        integer, intent(in) :: x
        integer, allocatable :: tmp(:)
        integer :: big
        big = size(fact_cache) + 1
        if (x > size(fact_cache)) then
            k = fact_of(x)
            return
        end if
        if (fact_cache(x) /= 0) then
            k = fact_cache(x) - big
            return
        end if
        k = fact_of(x)
        fact_cache(x) = k + big
        if (ncached == size(cached)) then
            allocate (tmp(2*ncached))
            tmp(1:ncached) = cached(1:ncached)
            call move_alloc(tmp, cached)
        end if
        ncached = ncached + 1
        cached(ncached) = x
    end function cached_fact

    !> Whether st has a fact or a guard that a change could drop.
    logical function has_facts(st)
        type(flow_t), intent(in) :: st
        has_facts = .false.
        if (.not. allocated(st%f)) return
        has_facts = size(st%f) > 0
        if (.not. has_facts) has_facts = any(st%g /= 0)
    end function has_facts

    !> Condition e as a fact: +k, -k (its opposite), or 0 where it cannot
    !> be followed (it calls a procedure, or refers to a name others may
    !> change). GT, GE and NE are the opposites of LE, LT and EQ, and .NOT.
    !> of its operand.
    recursive integer function fact_of(e) result(k)
        integer, intent(in) :: e
        character(:), allocatable :: text, names
        integer :: x, op
        logical :: ok
        k = 0
        x = unparen(e)
        if (x <= 0) return
        if (nodes(x)%kind == N_UNARY .and. nodes(x)%op == OP_NOT) then
            k = -fact_of(nodes(x)%a)
            return
        end if
        names = ' '
        ok = .true.
        if (nodes(x)%kind == N_BINARY) then
            op = nodes(x)%op
            select case (op)
            case (OP_GT, OP_GE, OP_NE)
                if (op == OP_GT) op = OP_LE
                if (op == OP_GE) op = OP_LT
                if (op == OP_NE) op = OP_EQ
                text = 'b'//itoa(op)//'('//fact_text(nodes(x)%a, names, ok)//','// &
                       fact_text(nodes(x)%b, names, ok)//')'
                if (ok) k = -fact_id(text, names, x)
                return
            case (OP_EQ)
                text = 'b'//itoa(op)//'('//fact_text(nodes(x)%a, names, ok)//','// &
                       fact_text(nodes(x)%b, names, ok)//')'
                if (ok) k = fact_id(text, names, x)
                return
            end select
        end if
        text = fact_text(x, names, ok)
        if (ok) k = fact_id(text, names)
    end function fact_of

    !> Expression e as text, for comparing conditions; its names added to
    !> names; ok false where it cannot be followed.
    recursive function fact_text(e, names, ok) result(s)
        integer, intent(in) :: e
        character(:), allocatable, intent(inout) :: names
        logical, intent(inout) :: ok
        character(:), allocatable :: s
        integer :: x, i
        s = '?'
        x = unparen(e)
        if (x <= 0 .or. .not. ok) then
            ok = .false.
            return
        end if
        select case (nodes(x)%kind)
        case (N_INT, N_REAL)
            s = upper(nodes(x)%name)
        case (N_LOGIC)
            s = '.'//itoa(int(nodes(x)%ival))//'.'
        case (N_STR)
            s = '"'//nodes(x)%name//'"'
        case (N_NAME)
            if (.not. fact_name(nodes(x)%name)) then
                ok = .false.
                return
            end if
            s = nodes(x)%name
            if (index(names, ' '//s//' ') == 0) names = names//s//' '
        case (N_UNARY)
            s = 'u'//itoa(nodes(x)%op)//'('//fact_text(nodes(x)%a, names, ok)//')'
        case (N_BINARY)
            s = 'b'//itoa(nodes(x)%op)//'('//fact_text(nodes(x)%a, names, ok)//','// &
                fact_text(nodes(x)%b, names, ok)//')'
        case (N_CALL)
            if (array_ref(x)) then
                if (.not. fact_name(nodes(x)%name)) then
                    ok = .false.
                    return
                end if
                if (index(names, ' '//nodes(x)%name//' ') == 0) names = names//nodes(x)%name//' '
            else if (.not. is_intrinsic(nodes(x)%name) .or. len(nodes(x)%name) == 0) then
                ok = .false.
                return
            end if
            s = nodes(x)%name//'('
            do i = 1, nkids(x)
                if (nodes(kid(x, i))%kind == N_KWARG) then
                    s = s//nodes(kid(x, i))%name//'='//fact_text(nodes(kid(x, i))%a, names, ok)//','
                else
                    s = s//fact_text(kid(x, i), names, ok)//','
                end if
            end do
            s = s//')'
        case default
            ok = .false.
        end select
    end function fact_text

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(:), allocatable :: s
        character(12) :: b
        write (b, '(i0)') i
        s = trim(b)
    end function itoa

    !> The number of the condition with this text (added if new).
    integer function fact_id(text, names, x) result(k)
        character(*), intent(in) :: text, names
        integer, intent(in), optional :: x
        type(fact_t), allocatable :: tmp(:)
        integer :: a, b
        do k = 1, nfacts
            if (facts(k)%text == text) return
        end do
        if (nfacts == size(facts)) then
            allocate (tmp(2*nfacts))
            tmp(1:nfacts) = facts(1:nfacts)
            call move_alloc(tmp, facts)
        end if
        nfacts = nfacts + 1
        facts(nfacts)%text = text
        facts(nfacts)%names = names
        facts(nfacts)%eq_name = ''
        facts(nfacts)%eq_value = ''
        k = nfacts
        ! (name == constant, or constant == name, for an EQ or NE x.)
        if (.not. present(x)) return
        a = unparen(nodes(x)%a)
        b = unparen(nodes(x)%b)
        if (nodes(a)%kind /= N_NAME) then
            a = unparen(nodes(x)%b)
            b = unparen(nodes(x)%a)
        end if
        if (nodes(a)%kind /= N_NAME) return
        select case (nodes(b)%kind)
        case (N_INT)
            if (verify(nodes(b)%name, '0123456789') /= 0) return
            facts(k)%eq_value = 'i'//nodes(b)%name
        case (N_STR)
            if (nodes(b)%b /= 0) return
            facts(k)%eq_value = 's'//trim(nodes(b)%name)
        case (N_LOGIC)
            facts(k)%eq_value = 'l'//itoa(int(nodes(b)%ival))
        case default
            return
        end select
        facts(k)%eq_name = nodes(a)%name
    end function fact_id

    !> State st on the paths where condition e has value truth: the fact
    !> added (an .AND. true, or an .OR. false, gives both operands); a path
    !> that contradicts a fact is dead; a variable whose guard is the
    !> opposite is set.
    recursive subroutine assume(e, truth, st)
        integer, intent(in) :: e
        logical, intent(in) :: truth
        type(flow_t), intent(inout) :: st
        integer :: x, k, j
        if (.not. st%live) return
        x = unparen(e)
        if (x <= 0) return
        if (nodes(x)%kind == N_BINARY) then
            if ((nodes(x)%op == OP_AND .and. truth) .or. (nodes(x)%op == OP_OR .and. .not. truth)) then
                call assume(nodes(x)%a, truth, st)
                call assume(nodes(x)%b, truth, st)
            end if
        end if
        if (nodes(x)%kind == N_UNARY .and. nodes(x)%op == OP_NOT) then
            call assume(nodes(x)%a, .not. truth, st)
            return
        end if
        k = cached_fact(x)
        if (k == 0) return
        if (.not. truth) k = -k
        call add_fact(k, st)
        ! (name == c true: name == d false for each other constant d.)
        if (k > 0 .and. st%live) then
            if (len(facts(k)%eq_name) > 0) then
                do j = 1, nfacts
                    if (j == k .or. .not. st%live) cycle
                    if (facts(j)%eq_name /= facts(k)%eq_name) cycle
                    if (facts(j)%eq_value == facts(k)%eq_value) cycle
                    if (facts(j)%eq_value(1:1) /= facts(k)%eq_value(1:1)) cycle
                    call add_fact(-j, st)
                end do
            end if
        end if
    end subroutine assume

    !> Fact k added to state st: a contradiction makes it dead; a variable
    !> whose guard is the opposite is set.
    subroutine add_fact(k, st)
        integer, intent(in) :: k
        type(flow_t), intent(inout) :: st
        integer, allocatable :: f(:)
        integer :: v
        if (any(st%f == -k)) then
            st = dead()
            return
        end if
        if (.not. any(st%f == k)) then
            if (size(st%f) >= 16) then
                f = [st%f(2:), k]
            else
                f = [st%f, k]
            end if
            call move_alloc(f, st%f)
        end if
        do v = 1, nv
            if (iand(st%s(v), 1) /= 0) then
                if (any(st%g(:, v) == -k)) then
                    st%s(v) = 2
                    st%g(:, v) = 0
                end if
            end if
        end do
    end subroutine add_fact

    !> The facts and guards of st that refer to a name of changed (a list
    !> ' a b '), dropped: their conditions may now have other values.
    subroutine forget(changed, st)
        character(*), intent(in) :: changed
        type(flow_t), intent(inout) :: st
        integer :: i, m, v
        if (len_trim(changed) == 0 .or. .not. allocated(st%f)) return
        m = 0
        do i = 1, size(st%f)
            if (.not. touched(abs(st%f(i)))) then
                m = m + 1
                st%f(m) = st%f(i)
            end if
        end do
        st%f = st%f(1:m)
        do v = 1, nv
            do i = 1, MAXG
                if (st%g(i, v) /= 0) then
                    if (touched(abs(st%g(i, v)))) st%g(i, v) = 0
                end if
            end do
        end do
    contains
        !> Whether a name of fact k (' a b ', each between blanks) is in
        !> changed.
        logical function touched(k)
            integer, intent(in) :: k
            integer :: a, b
            touched = .false.
            a = 2
            do while (a < len(facts(k)%names))
                b = index(facts(k)%names(a:), ' ') + a - 1
                if (b <= a) exit
                if (index(changed, facts(k)%names(a-1:b)) > 0) then
                    touched = .true.
                    return
                end if
                a = b + 1
            end do
        end function touched
    end subroutine forget

    !> The facts of st that expression e may make false: those referring to
    !> the arguments of a procedure it calls.
    subroutine side_effects(e, st)
        integer, intent(in) :: e
        type(flow_t), intent(inout) :: st
        character(:), allocatable :: changed
        integer :: k
        if (e <= 0 .or. nfacts == 0) return
        if (.not. has_facts(st)) return
        k = known_changes(e)
        if (k > 0) then
            call forget(changes(k)%s, st)
            return
        end if
        changed = ' '
        call call_names(e, changed)
        call keep_changes(e, changed)
        call forget(changed, st)
    end subroutine side_effects

    !> The slot of the names node n may change, if found already, or 0.
    integer function known_changes(n) result(k)
        integer, intent(in) :: n
        k = 0
        if (n <= size(change_slot)) k = change_slot(n)
    end function known_changes

    !> Keeps changed as the names node n may change.
    subroutine keep_changes(n, changed)
        integer, intent(in) :: n
        character(*), intent(in) :: changed
        type(names_t), allocatable :: tmp(:)
        integer :: i
        if (n > size(change_slot)) return
        if (nchanges == size(changes)) then
            allocate (tmp(2*nchanges))
            do i = 1, nchanges
                call move_alloc(changes(i)%s, tmp(i)%s)
                tmp(i)%node = changes(i)%node
            end do
            call move_alloc(tmp, changes)
        end if
        nchanges = nchanges + 1
        changes(nchanges)%s = changed
        changes(nchanges)%node = n
        change_slot(n) = nchanges
    end subroutine keep_changes

    !> The names in the arguments of the procedures expression e calls (not
    !> intrinsic functions, nor arrays), added to changed.
    recursive subroutine call_names(e, changed)
        integer, intent(in) :: e
        character(:), allocatable, intent(inout) :: changed
        integer :: i
        if (e <= 0) return
        if (nodes(e)%kind == N_CALL) then
            if (.not. array_ref(e) .and. .not. is_intrinsic(nodes(e)%name)) then
                do i = 1, nkids(e)
                    call all_names(kid(e, i), changed)
                end do
            end if
        end if
        call call_names(nodes(e)%a, changed)
        call call_names(nodes(e)%b, changed)
        call call_names(cfield(e), changed)
        call call_names(dfield(e), changed)
        do i = 1, nkids(e)
            call call_names(kid(e, i), changed)
        end do
    end subroutine call_names

    !> The facts of st that statement n may make false: those referring to a
    !> name it may change. (Constructs: their statements, and their
    !> conditions, where they are walked.)
    subroutine effects(n, st)
        integer, intent(in) :: n
        type(flow_t), intent(inout) :: st
        integer :: k
        if (nfacts == 0 .or. .not. st%live) return
        if (.not. has_facts(st)) return
        select case (nodes(n)%kind)
        case (N_DECL, N_IMPLICIT_NONE, N_USE, N_ACCESS, N_TYPEDEF, N_INTERFACE, N_DATA, N_NAMELIST, N_EQUIV, &
              N_COMMON, N_CONTINUE, N_ENUM_TYPE, N_ATTR, N_CONTAINS, N_IF, N_SELECT, N_SELECT_TYPE, &
              N_SELECT_RANK, N_DO, N_DO_WHILE, N_DO_FOREVER, N_DO_CONCURRENT, N_FORALL, N_WHERE, N_BLOCK, &
              N_ASSOCIATE, N_EXIT, N_CYCLE, N_RETURN, N_STOP, N_GOTO, N_ARITH_IF)
            return
        end select
        ! (changes_of may add to changes: its slot first.)
        k = changes_of(n)
        call forget(changes(k)%s, st)
    end subroutine effects

    !> The slot in changes of the names statement n (with the statements
    !> of a construct) may change, found once.
    integer function changes_of(n) result(k)
        integer, intent(in) :: n
        character(:), allocatable :: changed
        k = known_changes(n)
        if (k > 0) return
        changed = ' '
        call stmt_changes(n, changed)
        call keep_changes(n, changed)
        k = known_changes(n)
        if (k == 0) then
            ! (A node made after the table: not kept.)
            call keep_extra(changed)
            k = nchanges
        end if
    contains
        subroutine keep_extra(c)
            character(*), intent(in) :: c
            type(names_t), allocatable :: tmp(:)
            integer :: i
            if (nchanges == size(changes)) then
                allocate (tmp(2*nchanges))
                do i = 1, nchanges
                    call move_alloc(changes(i)%s, tmp(i)%s)
                    tmp(i)%node = changes(i)%node
                end do
                call move_alloc(tmp, changes)
            end if
            nchanges = nchanges + 1
            changes(nchanges)%s = c
            changes(nchanges)%node = 0
        end subroutine keep_extra
    end function changes_of

    !> The names statement n may change, added to changed: the variable it
    !> assigns, what it reads, the arguments of the procedures it calls,
    !> every name of a statement the analysis does not know; for a
    !> construct, those of its conditions and statements, and DO variables.
    recursive subroutine stmt_changes(n, changed)
        integer, intent(in) :: n
        character(:), allocatable, intent(inout) :: changed
        integer :: i, x
        if (n <= 0) return
        select case (nodes(n)%kind)
        case (N_DECL, N_IMPLICIT_NONE, N_USE, N_ACCESS, N_TYPEDEF, N_INTERFACE, N_DATA, N_NAMELIST, N_EQUIV, &
              N_COMMON, N_CONTINUE, N_ENUM_TYPE, N_ATTR, N_CONTAINS, N_EXIT, N_CYCLE, N_RETURN, N_STOP)
        case (N_GOTO, N_ARITH_IF)
            call call_names(nodes(n)%a, changed)
        case (N_IF, N_SELECT, N_SELECT_TYPE, N_SELECT_RANK, N_DO, N_DO_WHILE, N_DO_FOREVER, N_DO_CONCURRENT, &
              N_FORALL, N_WHERE, N_BLOCK, N_ASSOCIATE, N_ARM, N_CASE, N_TYPE_GUARD)
            select case (nodes(n)%kind)
            case (N_DO)
                changed = changed//plain_name(nodes(n)%a)//' '
            case (N_DO_CONCURRENT, N_FORALL, N_SELECT_TYPE, N_SELECT_RANK, N_ASSOCIATE)
                call all_names(nodes(n)%a, changed)
            end select
            call call_names(nodes(n)%a, changed)
            call call_names(nodes(n)%b, changed)
            call call_names(cfield(n), changed)
            call call_names(dfield(n), changed)
            do i = 1, nkids(n)
                call stmt_changes(kid(n, i), changed)
            end do
        case (N_ASSIGN)
            x = nodes(n)%a
            do while (x > 0)
                select case (nodes(x)%kind)
                case (N_NAME)
                    changed = changed//nodes(x)%name//' '
                    exit
                case (N_CALL)
                    changed = changed//nodes(x)%name//' '
                    exit
                case (N_SUBSTR, N_COMPONENT, N_COINDEX, N_UNARY)
                    x = nodes(x)%a
                case default
                    call all_names(nodes(n)%a, changed)
                    exit
                end select
            end do
            call call_names(nodes(n)%a, changed)
            call call_names(nodes(n)%b, changed)
        case (N_PRINT)
            if (nodes(n)%b > 0) then
                if (is_designator(nodes(n)%b)) call all_names(nodes(n)%b, changed)
            end if
            call all_names(cfield(n), changed)
            call all_names(nodes(n)%op, changed)
            call call_names(n, changed)
        case (N_READ)
            do i = 1, nkids(n)
                call all_names(kid(n, i), changed)
            end do
            call all_names(cfield(n), changed)
            call all_names(int(nodes(n)%ival), changed)
            call all_names(nodes(n)%op, changed)
            call call_names(n, changed)
        case default
            ! (CALL, OPEN and the other statements: every name they refer to.)
            call all_names(n, changed)
        end select
    end subroutine stmt_changes

    !> Whether DO loop n has constant limits giving an iteration at least.
    logical function runs_once(n)
        integer, intent(in) :: n
        integer(i8) :: lo, hi, step
        logical :: ok
        runs_once = .false.
        if (nodes(n)%kind /= N_DO) return
        call int_value(nodes(n)%b, lo, ok)
        if (.not. ok) return
        call int_value(cfield(n), hi, ok)
        if (.not. ok) return
        step = 1
        if (dfield(n) > 0) then
            call int_value(dfield(n), step, ok)
            if (.not. ok .or. step == 0) return
        end if
        runs_once = (step > 0 .and. lo <= hi) .or. (step < 0 .and. lo >= hi)
    end function runs_once

    !> The value of e if it is an INTEGER literal, or minus one.
    recursive subroutine int_value(e, val, ok)
        integer, intent(in) :: e
        integer(i8), intent(out) :: val
        logical, intent(out) :: ok
        integer :: ios, x
        ok = .false.
        val = 0
        x = e
        if (x <= 0) return
        if (nodes(x)%kind == N_UNARY .and. nodes(x)%op == OP_NEG) then
            call int_value(nodes(x)%a, val, ok)
            val = -val
            return
        end if
        if (nodes(x)%kind /= N_INT) return
        if (index(nodes(x)%name, '_') > 0) return
        read (nodes(x)%name, *, iostat=ios) val
        ok = ios == 0
    end subroutine int_value

    !> Whether keyword argument name of statement s (OPEN, INQUIRE, ALLOCATE,
    !> ...) is set by it.
    logical function sets_specifier(s, name) result(yes)
        type(node_t), intent(in) :: s
        character(*), intent(in) :: name
        select case (name)
        case ('iostat', 'iomsg', 'newunit', 'stat', 'errmsg', 'acquired_lock')
            yes = .true.
        case ('unit', 'file', 'id')
            yes = .false.
        case default
            yes = s%kind == N_IOCTL .and. s%name == 'inquire'
        end select
    end function sets_specifier

    !> Whether e is a variable (or part of one) that a statement may set.
    logical function is_designator(e)
        integer, intent(in) :: e
        is_designator = .false.
        if (e <= 0) return
        select case (nodes(e)%kind)
        case (N_NAME, N_SUBSTR, N_COMPONENT)
            is_designator = .true.
        case (N_CALL)
            is_designator = find_var(nodes(e)%name) > 0 .or. (.not. is_intrinsic(nodes(e)%name) .and. &
                                                             proc_named(nodes(e)%name) == 0)
        end select
    end function is_designator

    !> e, a variable or part of one, set (its subscripts used).
    recursive subroutine define(e, st)
        integer, intent(in) :: e
        type(flow_t), intent(inout) :: st
        integer :: v, i
        if (e <= 0) return
        select case (nodes(e)%kind)
        case (N_NAME)
            v = find_var(nodes(e)%name)
            if (v > 0) st%s(v) = 2
        case (N_CALL)
            call subscripts(e, st)
            v = find_var(nodes(e)%name)
            if (v > 0) st%s(v) = 2
        case (N_SUBSTR)
            call uses(nodes(e)%b, st)
            call define(nodes(e)%a, st)
        case (N_COMPONENT)
            do i = 1, nkids(e)
                call uses(kid(e, i), st)
            end do
            call define(nodes(e)%a, st)
        case (N_IMPLIED_DO)
            call uses(nodes(e)%b, st)
            call uses(cfield(e), st)
            call uses(dfield(e), st)
            call define(nodes(e)%a, st)
            do i = 1, nkids(e)
                call define(kid(e, i), st)
            end do
        case (N_COINDEX)
            call define(nodes(e)%a, st)
        case default
            call uses(e, st)
        end select
    end subroutine define

    !> The subscripts of designator e used (not its variable).
    recursive subroutine subscripts(e, st)
        integer, intent(in) :: e
        type(flow_t), intent(inout) :: st
        integer :: i
        if (e <= 0) return
        select case (nodes(e)%kind)
        case (N_CALL, N_COMPONENT)
            do i = 1, nkids(e)
                call uses(kid(e, i), st)
            end do
            if (nodes(e)%kind == N_COMPONENT) call subscripts(nodes(e)%a, st)
        case (N_SUBSTR)
            call uses(nodes(e)%b, st)
            call subscripts(nodes(e)%a, st)
        case (N_KWARG)
            call subscripts(nodes(e)%a, st)
        end select
    end subroutine subscripts

    !> Variable v referred to at node n in state st: reported, once, where a
    !> path reaches with it unset.
    subroutine check(v, n, st)
        integer, intent(in) :: v, n
        type(flow_t), intent(in) :: st
        if (quiet .or. .not. st%live .or. vars(v)%reported) return
        if (iand(st%s(v), 1) == 0) return
        if (.not. warning_on(W_MAYBE_UNINITIALIZED)) return
        ! (An array, or a CHARACTER variable, may be set in parts: reported
        ! only where no path has set any.)
        if ((vars(v)%array .or. vars(v)%char) .and. iand(st%s(v), 2) /= 0) return
        vars(v)%reported = .true.
        if (iand(st%s(v), 2) /= 0) then
            call warning(W_MAYBE_UNINITIALIZED, nodes(n)%line, nodes(n)%col, '"'//vars(v)%name// &
                         '" may be used uninitialized')
        else
            call warning(W_MAYBE_UNINITIALIZED, nodes(n)%line, nodes(n)%col, '"'//vars(v)%name// &
                         '" is used uninitialized')
        end if
    end subroutine check

    !> The values expression e uses, in state st (a reference to a function
    !> may set its arguments).
    recursive subroutine uses(e, st)
        integer, intent(in) :: e
        type(flow_t), intent(inout) :: st
        integer :: v, i, x
        if (e <= 0) return
        select case (nodes(e)%kind)
        case (N_INT, N_REAL, N_LOGIC, N_STR, N_BOZ)
        case (N_NAME)
            v = find_var(nodes(e)%name)
            if (v > 0) call check(v, e, st)
        case (N_CALL)
            v = find_var(nodes(e)%name)
            if (v > 0) then
                ! An array element, or a substring (x(1:3)); else a
                ! reference to the function whose result it is.
                if (vars(v)%array .or. (vars(v)%char .and. nkids(e) == 1 .and. &
                                        nodes(kid(e, 1))%kind == N_RANGE)) then
                    call check(v, e, st)
                    call subscripts(e, st)
                    return
                end if
            end if
            if (index(INQUIRY, ' '//nodes(e)%name//' ') > 0 .and. is_intrinsic(nodes(e)%name)) then
                do i = 1, nkids(e)
                    x = kid(e, i)
                    if (nodes(x)%kind == N_KWARG) x = nodes(x)%a
                    if (is_designator(x)) then
                        call subscripts(x, st)
                    else
                        call uses(x, st)
                    end if
                end do
            else if (is_intrinsic(nodes(e)%name)) then
                do i = 1, nkids(e)
                    x = kid(e, i)
                    ! (MOLD, of TRANSFER or NULL, is not referenced.)
                    if (is_mold(e, i)) then
                        if (nodes(x)%kind == N_KWARG) x = nodes(x)%a
                        if (is_designator(x)) then
                            call subscripts(x, st)
                            cycle
                        end if
                    end if
                    call uses(x, st)
                end do
            else
                call call_args(e, nodes(e)%name, st)
            end if
        case (N_KWARG)
            call uses(nodes(e)%a, st)
        case (N_IMPLIED_DO)
            call uses(nodes(e)%b, st)
            call uses(cfield(e), st)
            call uses(dfield(e), st)
            v = find_var(plain_name(nodes(e)%a))
            if (v > 0) st%s(v) = 2
            do i = 1, nkids(e)
                call uses(kid(e, i), st)
            end do
        case (N_ARRAY_CONS)
            do i = 1, nkids(e)
                call uses(kid(e, i), st)
            end do
        case (N_COMPONENT)
            ! x%c(...): the arguments of a type-bound procedure, which may
            ! set those that are variables, or a component's subscripts.
            call uses(nodes(e)%a, st)
            call call_args(e, '', st)
        case default
            call uses(nodes(e)%a, st)
            call uses(nodes(e)%b, st)
            call uses(cfield(e), st)
            call uses(dfield(e), st)
            do i = 1, nkids(e)
                call uses(kid(e, i), st)
            end do
        end select
    end subroutine uses

    !> Whether argument i of intrinsic reference e is its MOLD.
    logical function is_mold(e, i)
        integer, intent(in) :: e, i
        integer :: x
        x = kid(e, i)
        if (nodes(x)%kind == N_KWARG) then
            is_mold = nodes(x)%name == 'mold'
        else
            is_mold = (nodes(e)%name == 'transfer' .and. i == 2) .or. nodes(e)%name == 'null'
        end if
    end function is_mold

    !> The actual arguments (kids of n) of a reference to procedure name: a
    !> variable given to a dummy of the program's procedure declared
    !> INTENT(IN) or VALUE is used; to another dummy of it, or to a procedure
    !> the file does not have, set; other expressions are used.
    recursive subroutine call_args(n, name, st)
        integer, intent(in) :: n
        character(*), intent(in) :: name
        type(flow_t), intent(inout) :: st
        integer :: f, i, x, intent
        character(:), allocatable :: dname
        f = 0
        if (len(name) > 0) f = proc_named(name)
        do i = 1, nkids(n)
            x = kid(n, i)
            dname = ''
            if (nodes(x)%kind == N_KWARG) then
                dname = nodes(x)%name
                x = nodes(x)%a
            else if (f > 0) then
                if (nodes(f)%a > 0) then
                    if (i <= nkids(nodes(f)%a)) dname = nodes(kid(nodes(f)%a, i))%name
                end if
            end if
            if (.not. is_designator(x)) then
                call uses(x, st)
                cycle
            end if
            intent = 0
            if (f > 0 .and. len(dname) > 0) intent = dummy_intent(f, dname)
            if (intent == DECL_INTENT_IN .or. intent == DECL_VALUE) then
                call uses(x, st)
            else
                call define(x, st)
            end if
        end do
    end subroutine call_args

    !> DECL_INTENT_IN (or DECL_VALUE) if dummy name of procedure f is
    !> declared so; else 0.
    integer function dummy_intent(f, name) result(intent)
        integer, intent(in) :: f
        character(*), intent(in) :: name
        integer :: i, j, s, bits
        intent = 0
        do i = 1, nkids(f)
            s = kid(f, i)
            if (nodes(s)%kind /= N_DECL) cycle
            do j = 1, nkids(s)
                if (nodes(kid(s, j))%name /= name) cycle
                bits = int(nodes(s)%ival)
                if (iand(bits, DECL_INTENT_IN) /= 0) intent = DECL_INTENT_IN
                if (iand(bits, DECL_VALUE) /= 0 .and. iand(bits, DECL_INTENT_OUT + DECL_INTENT_INOUT) == 0) &
                    intent = DECL_VALUE
                ! (A pointer or allocatable INTENT(IN) dummy's target may be
                ! set; it is a use all the same.)
                return
            end do
        end do
    end function dummy_intent


    ! ---------------------------------------------------- typed warnings

    !> The warnings that need types, under unit n, with the scopes
    !> enclosing it.
    recursive subroutine typed(n)
        integer, intent(in) :: n
        integer :: i, j, s
        if (n <= 0) return
        select case (nodes(n)%kind)
        case (N_FILE)
            do i = 1, nkids(n)
                call typed(kid(n, i))
            end do
        case (N_MODULE, N_FUNCTION, N_PROGRAM)
            if (nscopes == size(scopes)) return
            nscopes = nscopes + 1
            scopes(nscopes) = n
            do i = 1, nkids(n)
                s = kid(n, i)
                select case (nodes(s)%kind)
                case (N_FUNCTION)
                    call typed(s)
                case (N_CONTAINS)
                    do j = 1, nkids(s)
                        call typed(kid(s, j))
                    end do
                case default
                    call typed_node(s)
                end select
            end do
            nscopes = nscopes - 1
        end select
    end subroutine typed

    !> The statements and expressions under n.
    recursive subroutine typed_node(n)
        integer, intent(in) :: n
        integer :: i
        if (n <= 0 .or. n > size(nodes)) return
        if (seen(n)) return
        seen(n) = .true.
        select case (nodes(n)%kind)
        case (N_FUNCTION, N_CONTAINS, N_INTERFACE, N_TYPEDEF)
            return
        case (N_DECL)
            call initializers(n)
        case (N_ASSIGN)
            call converted(nodes(n)%b, ann(nodes(n)%a), target_len(nodes(n)%a), .false.)
        case (N_DO)
            if (warning_on(W_CONVERSION) .and. nodes(n)%a > 0) then
                call narrowed(nodes(n)%b, ann(nodes(n)%a), .false.)
                call narrowed(cfield(n), ann(nodes(n)%a), .false.)
                call narrowed(dfield(n), ann(nodes(n)%a), .false.)
            end if
        case (N_PRINT)
            if (warning_on(W_FORMAT_REVERSION) .or. warning_on(W_FORMAT_UNUSED)) call format_items(n)
            if (warning_on(W_IMPLICIT_OPEN)) call io_unit(n)
        case (N_READ)
            if (warning_on(W_IMPLICIT_OPEN)) call io_unit(n)
        case (N_IOCTL)
            if (warning_on(W_IMPLICIT_OPEN) .and. nodes(n)%name == 'open') call open_unit(n)
        case (N_BINARY)
            call binary(n)
        case (N_CALL, N_CALL_STMT)
            if (warning_on(W_UNNAMED_OPTIONAL)) call unnamed_optional(n)
        end select
        call typed_node(nodes(n)%a)
        call typed_node(nodes(n)%b)
        call typed_node(cfield(n))
        call typed_node(dfield(n))
        do i = 1, nkids(n)
            call typed_node(kid(n, i))
        end do
    end subroutine typed_node

    !> `-Wunnamed-optional`: call n gives an argument by position to an
    !> OPTIONAL dummy of a procedure with an explicit interface. Which
    !> optional arguments a call has is clear only with their keywords, and
    !> a dummy added to the procedure shifts the meaning of those given by
    !> position.
    subroutine unnamed_optional(n)
        integer, intent(in) :: n
        type(why_t), allocatable :: kws(:)
        integer :: at
        call optional_keywords(n, kws, at)
        if (at == 0) return
        call warning(W_UNNAMED_OPTIONAL, nodes(kid(n, at))%line, nodes(kid(n, at))%col, &
                     'argument of OPTIONAL dummy "'//kws(at)%s//'" of "'//nodes(ann(n)%proc)%name// &
                     '" given by position: name it, as '//kws(at)%s//'=')
    end subroutine unnamed_optional

    !> The initializers of declaration d, converted to its type.
    subroutine initializers(d)
        integer, intent(in) :: d
        integer :: j, e
        type(tinfo_t) :: t
        integer :: tl
        if (iand(nodes(d)%ival, int(DECL_POINTER, kind=i8)) /= 0) return
        do j = 1, nkids(d)
            e = kid(d, j)
            if (nodes(e)%kind /= N_ENTITY .or. nodes(e)%a == 0 .or. nodes(e)%ival == 1) cycle
            t = name_tinfo(scopes(nscopes), nodes(e)%name)
            if (t%ty == TT_NONE) t = decl_tinfo(d)
            tl = -1
            if (nodes(d)%op == BASE_CHARACTER) tl = length_of(d)
            call converted(nodes(e)%a, t, tl, .true.)
        end do
    end subroutine initializers

    !> The type declaration d gives, where its kind is a literal (or none).
    function decl_tinfo(d) result(t)
        integer, intent(in) :: d
        type(tinfo_t) :: t
        integer :: k
        t = tinfo_t()
        k = 4
        if (nodes(d)%a /= 0) k = const_int(nodes(d)%a)
        select case (nodes(d)%op)
        case (BASE_REAL); t%ty = TT_REAL
        case (BASE_DOUBLE); t%ty = TT_REAL; k = 8
        case (BASE_COMPLEX); t%ty = TT_COMPLEX
        case (BASE_DCOMPLEX); t%ty = TT_COMPLEX; k = 8
        case (BASE_CHARACTER); t%ty = TT_CHAR; k = 1
        case default; return
        end select
        if (k <= 0) t%ty = TT_NONE
        t%kind = k
    end function decl_tinfo

    !> Value e converted to type t (of a variable of CHARACTER length tl, or
    !> -1 for unknown), as assignment or an initializer converts it.
    subroutine converted(e, t, tl, init)
        integer, intent(in) :: e, tl
        type(tinfo_t), intent(in) :: t
        logical, intent(in) :: init
        integer :: vl
        if (e <= 0) return
        if (warning_on(W_CONVERSION)) call narrowed(e, t, init)
        if (t%ty == TT_REAL .or. t%ty == TT_COMPLEX) then
            call int_quotient(e, t)
            call widened(e, t)
        else if (t%ty == TT_CHAR .and. tl >= 0) then
            vl = const_len(e)
            if (vl > tl) then
                if (init) then
                    call warning(W_CHARACTER_TRUNCATION, nodes(e)%line, nodes(e)%col, &
                                 'CHARACTER expression is being truncated ('//int_str(int(vl, kind=i8))//'/'// &
                                 int_str(int(tl, kind=i8))//')')
                else
                    call warning(W_CHARACTER_TRUNCATION, nodes(e)%line, nodes(e)%col, &
                                 'CHARACTER expression will be truncated in assignment ('//int_str(int(vl, kind=i8))// &
                                 '/'//int_str(int(tl, kind=i8))//')')
                end if
            end if
        end if
    end subroutine converted

    !> `-Wconversion`: value e converted to type t, as assignment, an
    !> initializer (init) or DO limits convert it, where that may change it
    !> (as gfortran's -Wconversion): REAL or COMPLEX to INTEGER, COMPLEX to
    !> REAL, to a lower kind of the same type, and INTEGER to REAL or
    !> COMPLEX of a lower kind. A constant (of literals and named constants)
    !> only where its value changes, whatever the types; an initializer
    !> that is not such a constant (a constant expression with functions in
    !> it) not at all, as gfortran, which evaluates it.
    subroutine narrowed(e, t, init)
        integer, intent(in) :: e
        type(tinfo_t), intent(in) :: t
        logical, intent(in) :: init
        type(tinfo_t) :: s
        real(qp) :: v
        logical :: ok, is_int, narrow
        if (e <= 0 .or. e > size(ann)) return
        s = ann(e)
        if (s%kind <= 0 .or. t%kind <= 0) return
        if (s%ty == t%ty .and. s%kind == t%kind) return
        if (s%ty /= TT_INT .and. s%ty /= TT_REAL .and. s%ty /= TT_COMPLEX) return
        select case (t%ty)
        case (TT_INT)
            narrow = s%ty == TT_REAL .or. s%ty == TT_COMPLEX .or. s%kind > t%kind
        case (TT_REAL)
            narrow = s%ty == TT_COMPLEX .or. s%kind > t%kind
        case (TT_COMPLEX)
            narrow = s%kind > t%kind
        case default
            return
        end select
        ok = .false.
        if (s%ty /= TT_COMPLEX) call const_value(e, 0, v, is_int, ok)
        if (ok) then
            if (s%ty == TT_REAL) v = in_kind(v, s%kind)
            if (fits(v, t)) return
            call warning(W_CONVERSION, nodes(e)%line, nodes(e)%col, 'change of value in conversion from '// &
                         type_text(s)//' to '//type_text(t))
        else if (narrow .and. .not. init) then
            call warning(W_CONVERSION, nodes(e)%line, nodes(e)%col, 'possible change of value in conversion '// &
                         'from '//type_text(s)//' to '//type_text(t))
        end if
    contains
        !> v as a REAL of kind k holds it.
        real(qp) function in_kind(v, k) result(r)
            real(qp), intent(in) :: v
            integer, intent(in) :: k
            r = v
            if (k == 4) r = real(real(v, kind=sp), kind=qp)
            if (k == 8) r = real(real(v, kind=dp), kind=qp)
        end function in_kind

        !> Whether type t holds the value v exactly.
        logical function fits(v, t)
            real(qp), intent(in) :: v
            type(tinfo_t), intent(in) :: t
            fits = .false.
            select case (t%ty)
            case (TT_INT)
                if (v /= aint(v)) return
                select case (t%kind)
                case (1); fits = v >= -128 .and. v <= 127
                case (2); fits = v >= -32768 .and. v <= 32767
                case (4); fits = v >= -real(huge(1), kind=qp) - 1 .and. v <= real(huge(1), kind=qp)
                case default; fits = v >= -real(huge(1_i8), kind=qp) - 1 .and. v <= real(huge(1_i8), kind=qp)
                end select
            case (TT_REAL, TT_COMPLEX)
                select case (t%kind)
                case (4); fits = abs(v) <= real(huge(1.0_sp), kind=qp) .and. in_kind(v, 4) == v
                case (8); fits = abs(v) <= real(huge(1.0_dp), kind=qp) .and. in_kind(v, 8) == v
                case default; fits = .true.
                end select
            end select
        end function fits
    end subroutine narrowed

    !> The value of e, a constant of INTEGER and REAL literals (of any kind)
    !> and named constants whose values are such, by +, - , * and /, in
    !> REAL(16) arithmetic (INTEGER division truncating); is_int whether it
    !> is INTEGER. ok is false for anything else. depth limits the named
    !> constants followed.
    recursive subroutine const_value(e, depth, v, is_int, ok)
        integer, intent(in) :: e, depth
        real(qp), intent(out) :: v
        logical, intent(out) :: is_int, ok
        real(qp) :: a, b
        logical :: ia, ib
        character(:), allocatable :: txt
        integer :: x, d, j, ios, k
        v = 0
        is_int = .false.
        ok = .false.
        x = unparen(e)
        if (x <= 0 .or. depth > 20) return
        select case (nodes(x)%kind)
        case (N_INT, N_REAL)
            txt = nodes(x)%name
            k = index(txt, '_')
            if (k > 0) txt = txt(1:k - 1)
            do k = 1, len(txt)
                if (scan(txt(k:k), 'dDqQ') > 0) txt(k:k) = 'e'
            end do
            read (txt, *, iostat=ios) v
            ok = ios == 0
            is_int = nodes(x)%kind == N_INT
        case (N_UNARY)
            if (nodes(x)%op /= OP_NEG .and. nodes(x)%op /= OP_PLUS) return
            call const_value(nodes(x)%a, depth, v, is_int, ok)
            if (nodes(x)%op == OP_NEG) v = -v
        case (N_BINARY)
            call const_value(nodes(x)%a, depth, a, ia, ok)
            if (.not. ok) return
            call const_value(nodes(x)%b, depth, b, ib, ok)
            if (.not. ok) return
            is_int = ia .and. ib
            select case (nodes(x)%op)
            case (OP_ADD); v = a + b
            case (OP_SUB); v = a - b
            case (OP_MUL); v = a*b
            case (OP_DIV)
                if (b == 0) then
                    ok = .false.
                    return
                end if
                v = a/b
                if (is_int) v = aint(v)
            case default
                ok = .false.
            end select
        case (N_NAME)
            d = find_decl(nodes(x)%name)
            if (d == 0) return
            if (iand(nodes(d)%ival, int(DECL_PARAMETER, kind=i8)) == 0) return
            do j = 1, nkids(d)
                if (nodes(kid(d, j))%name /= nodes(x)%name) cycle
                call const_value(nodes(kid(d, j))%a, depth + 1, v, is_int, ok)
                ! (Its value is of its declared type.)
                if (ok .and. (nodes(d)%op == BASE_INTEGER .neqv. is_int)) ok = .false.
                return
            end do
        end select
    end subroutine const_value

    !> The type t as Fortran names it: INTEGER(4), REAL(8), COMPLEX(4).
    function type_text(t) result(s)
        type(tinfo_t), intent(in) :: t
        character(:), allocatable :: s
        select case (t%ty)
        case (TT_INT); s = 'INTEGER('//int_str(int(t%kind, kind=i8))//')'
        case (TT_COMPLEX); s = 'COMPLEX('//int_str(int(t%kind, kind=i8))//')'
        case default; s = 'REAL('//int_str(int(t%kind, kind=i8))//')'
        end select
    end function type_text

    !> `-Wimplicit-open`: the unit of READ or WRITE n, where it is a
    !> constant other than the preconnected 0, 5 and 6, kept to compare with
    !> the units of the OPEN statements (implicit_opens).
    subroutine io_unit(n)
        integer, intent(in) :: n
        integer :: u
        integer, allocatable :: t(:, :)
        if (nodes(n)%b <= 0) return
        u = const_int(nodes(n)%b)
        if (u < 0 .or. u == 0 .or. u == 5 .or. u == 6) return
        if (.not. allocated(io_units)) allocate (io_units(3, 16))
        if (nio_units == size(io_units, dim=2)) then
            allocate (t(3, 2*nio_units))
            t(:, 1:nio_units) = io_units(:, 1:nio_units)
            call move_alloc(t, io_units)
        end if
        nio_units = nio_units + 1
        io_units(:, nio_units) = [u, nodes(n)%line, nodes(n)%col]
    end subroutine io_unit

    !> The unit of OPEN statement n, if constant; otherwise (but NEWUNIT=)
    !> any unit may be open.
    subroutine open_unit(n)
        integer, intent(in) :: n
        integer :: j, x, u
        do j = 1, nkids(n)
            x = kid(n, j)
            if (nodes(x)%kind /= N_KWARG) cycle
            if (nodes(x)%name /= 'unit') cycle
            u = const_int(nodes(x)%a)
            if (u >= 0) then
                open_units = [open_units, u]
            else
                open_unknown = .true.
            end if
        end do
    end subroutine open_unit

    !> `-Wimplicit-open`: each constant unit that READ or WRITE uses (its
    !> first use) and no OPEN of the program names, which a processor
    !> connects to a file of its own naming (gfortran's and ifx's fort.N):
    !> usually a mistyped unit, or a missing OPEN. Nothing where an OPEN has
    !> a unit that is not constant.
    subroutine implicit_opens()
        integer :: k, j
        logical :: first
        if (open_unknown) return
        do k = 1, nio_units
            if (any(open_units == io_units(1, k))) cycle
            first = .true.
            do j = 1, k - 1
                if (io_units(1, j) == io_units(1, k)) first = .false.
            end do
            if (.not. first) cycle
            call warning(W_IMPLICIT_OPEN, io_units(2, k), io_units(3, k), 'unit '// &
                         int_str(int(io_units(1, k), kind=i8))//' is used but no OPEN statement opens it: it is '// &
                         'connected to a file the compiler names (fort.'//int_str(int(io_units(1, k), kind=i8))//' with gfortran)')
        end do
    end subroutine implicit_opens

    !> `-Wunreachable`: in each statement list under n, of unit u (not its
    !> internal procedures), the first statement after one that always
    !> leaves the list (RETURN, STOP, ERROR STOP, GO TO, an arithmetic IF,
    !> EXIT, CYCLE) that has no label, which nothing can then reach.
    !> `-Wzerotrip`: a DO loop whose constant limits give no iteration, as
    !> gfortran's.
    recursive subroutine unreachable(n, u)
        integer, intent(in) :: n, u
        integer :: j, x
        integer(i8) :: lo, hi, step
        logical :: ok, okh, oks
        character(:), allocatable :: gone
        if (n <= 0 .or. n > size(nodes)) return
        select case (nodes(n)%kind)
        case (N_FUNCTION)
            if (n /= u) return
        case (N_CONTAINS, N_INTERFACE, N_TYPEDEF)
            return
        case (N_DO)
            if (warning_on(W_ZEROTRIP)) then
                call int_value(nodes(n)%b, lo, ok)
                call int_value(cfield(n), hi, okh)
                step = 1
                oks = .true.
                if (dfield(n) > 0) call int_value(dfield(n), step, oks)
                if (ok .and. okh .and. oks .and. step /= 0) then
                    if ((step > 0 .and. lo > hi) .or. (step < 0 .and. lo < hi)) &
                        call warning(W_ZEROTRIP, nodes(n)%line, nodes(n)%col, 'DO loop will be executed zero times')
                end if
            end if
        end select
        gone = ''
        do j = 1, nkids(n)
            x = kid(n, j)
            if (len(gone) > 0 .and. warning_on(W_UNREACHABLE)) then
                if (executable(x) .and. nodes(x)%label == 0) then
                    call warning(W_UNREACHABLE, nodes(x)%line, nodes(x)%col, 'this statement cannot be reached: '// &
                                 'it follows '//gone//' and has no label')
                    gone = ''
                end if
            end if
            call unreachable(x, u)
            if (leaves(x)) gone = leave_name(x)
        end do
    contains
        logical function leaves(x)
            integer, intent(in) :: x
            select case (nodes(x)%kind)
            case (N_RETURN, N_EXIT, N_CYCLE, N_ARITH_IF)
                leaves = .true.
            case (N_STOP)
                leaves = nodes(x)%ival /= 2
            case (N_GOTO)
                leaves = nodes(x)%op /= 1
            case default
                leaves = .false.
            end select
        end function leaves

        function leave_name(x) result(s)
            integer, intent(in) :: x
            character(:), allocatable :: s
            select case (nodes(x)%kind)
            case (N_RETURN); s = 'a RETURN'
            case (N_EXIT); s = 'an EXIT'
            case (N_CYCLE); s = 'a CYCLE'
            case (N_ARITH_IF); s = 'an arithmetic IF'
            case (N_GOTO); s = 'a GO TO'
            case default
                s = 'a STOP'
                if (nodes(x)%ival == 1) s = 'an ERROR STOP'
            end select
        end function leave_name

        logical function executable(x)
            integer, intent(in) :: x
            select case (nodes(x)%kind)
            case (N_DECL, N_USE, N_IMPLICIT_NONE, N_ACCESS, N_DATA, N_NAMELIST, N_COMMON, N_EQUIV, N_ATTR, &
                  N_INTERFACE, N_TYPEDEF, N_ENUM_TYPE, N_CONTAINS, N_FUNCTION)
                executable = .false.
            case default
                executable = .true.
            end select
        end function executable
    end subroutine unreachable

    !> An arithmetic operation of REAL or COMPLEX type: its INTEGER operand
    !> converted, and its default REAL operand widened (and, for
    !> -Wconversion, an operand whose conversion may change it, as an
    !> INTEGER(8) one in a default REAL sum); and an INTEGER division of
    !> constants with a remainder.
    subroutine binary(n)
        integer, intent(in) :: n
        type(tinfo_t) :: t
        integer(i8) :: p, q
        logical :: okp, okq
        select case (nodes(n)%op)
        case (OP_ADD, OP_SUB, OP_MUL, OP_DIV)
        case default
            return
        end select
        t = ann(n)
        if (t%ty == TT_INT .and. nodes(n)%op == OP_DIV) then
            call int_value(nodes(n)%a, p, okp)
            call int_value(nodes(n)%b, q, okq)
            if (okp .and. okq) then
                if (q /= 0) then
                    if (mod(p, q) /= 0) call warning(W_INTEGER_DIVISION, nodes(n)%line, nodes(n)%col, &
                                                     'INTEGER division truncated to constant '//int_str(p/q))
                end if
            end if
            return
        end if
        if (t%ty /= TT_REAL .and. t%ty /= TT_COMPLEX) return
        call operand(nodes(n)%a)
        call operand(nodes(n)%b)
    contains
        subroutine operand(o)
            integer, intent(in) :: o
            if (o <= 0) return
            if (warning_on(W_CONVERSION)) call narrowed(o, t, .false.)
            if (ann(o)%ty == TT_INT) then
                call int_quotient(o, t)
            else
                call widened(o, t)
            end if
        end subroutine operand
    end subroutine binary

    !> e, of INTEGER type, converted to t: an INTEGER division in it whose
    !> quotient is converted (through +, - and *, not in a function's
    !> arguments) truncates first.
    recursive subroutine int_quotient(e, t)
        integer, intent(in) :: e
        type(tinfo_t), intent(in) :: t
        integer :: x, i
        x = unparen(e)
        if (x <= 0) return
        if (nodes(x)%kind == N_ARRAY_CONS .and. nodes(x)%op == 0) then
            do i = 1, nkids(x)
                call int_quotient(kid(x, i), t)
            end do
            return
        end if
        if (ann(x)%ty /= TT_INT) return
        select case (nodes(x)%kind)
        case (N_BINARY)
            select case (nodes(x)%op)
            case (OP_DIV)
                call warning(W_INTEGER_DIVISION, nodes(x)%line, nodes(x)%col, 'INTEGER division: the quotient is '// &
                             'truncated before its conversion to '//tname(t))
            case (OP_ADD, OP_SUB, OP_MUL)
                call int_quotient(nodes(x)%a, t)
                call int_quotient(nodes(x)%b, t)
            end select
        case (N_UNARY)
            if (nodes(x)%op == OP_NEG .or. nodes(x)%op == OP_PLUS) call int_quotient(nodes(x)%a, t)
        end select
    end subroutine int_quotient

    !> e, a default REAL (or COMPLEX) constant of literals, converted to the
    !> higher kind of t: reported where its value is not the constant's.
    recursive subroutine widened(e, t)
        integer, intent(in) :: e
        type(tinfo_t), intent(in) :: t
        integer :: x, i
        real(sp) :: v4
        real(qp) :: vq
        logical :: ok
        character(:), allocatable :: msg, txt
        x = e
        if (x <= 0) return
        if (nodes(x)%kind == N_ARRAY_CONS .and. nodes(x)%op == 0) then
            do i = 1, nkids(x)
                call widened(kid(x, i), t)
            end do
            return
        end if
        if (t%kind <= 4) return
        if (ann(x)%ty /= TT_REAL .and. ann(x)%ty /= TT_COMPLEX) return
        if (ann(x)%kind /= 4) return
        if (nodes(x)%kind == N_CPLX) then
            call widened(nodes(x)%a, t)
            call widened(nodes(x)%b, t)
            return
        end if
        if (.not. has_real(x)) return
        call evaluate(x, v4, vq, ok)
        if (.not. ok) return
        if (real(v4, kind=qp) == vq) return
        txt = literal_text(x)
        if (len(txt) > 0) then
            msg = 'default REAL constant '//txt//' is '//g15(real(v4, kind=dp))//' as '//tname(t)// &
                  ': write it with the kind'
            if (t%kind == 8) msg = msg//', as '//double_text(txt)
        else
            msg = 'default REAL constant expression is '//g15(real(v4, kind=dp))//' as '//tname(t)//', not '// &
                  g15(real(vq, kind=dp))//': write its constants with the kind'
        end if
        call warning(W_PRECISION_LOSS, nodes(x)%line, nodes(x)%col, msg)
    end subroutine widened

    !> Whether e has a REAL literal in it.
    recursive logical function has_real(e) result(yes)
        integer, intent(in) :: e
        yes = .false.
        if (e <= 0) return
        if (nodes(e)%kind == N_REAL) then
            yes = .true.
            return
        end if
        yes = has_real(nodes(e)%a) .or. has_real(nodes(e)%b)
    end function has_real

    !> The text of e if it is a REAL literal (or one negated), else ''.
    function literal_text(e) result(s)
        integer, intent(in) :: e
        character(:), allocatable :: s
        s = ''
        if (nodes(e)%kind == N_REAL) then
            s = nodes(e)%name
        else if (nodes(e)%kind == N_UNARY .and. nodes(e)%op == OP_NEG) then
            if (nodes(nodes(e)%a)%kind == N_REAL) s = '-'//nodes(nodes(e)%a)%name
        end if
    end function literal_text

    !> REAL literal s written as a double precision one (0.1 as 0.1d0).
    function double_text(s) result(d)
        character(*), intent(in) :: s
        character(:), allocatable :: d
        integer :: k
        k = scan(s, 'eE')
        if (k > 0) then
            d = s(1:k - 1)//'d'//s(k + 1:)
        else
            d = s//'d0'
        end if
    end function double_text

    !> The value of e, a constant of default REAL and INTEGER literals by +,
    !> -, * and /: in REAL(4) arithmetic (v4) and in REAL(16) (vq). ok is
    !> false for any other expression (as one with a kind).
    recursive subroutine evaluate(e, v4, vq, ok)
        integer, intent(in) :: e
        real(sp), intent(out) :: v4
        real(qp), intent(out) :: vq
        logical, intent(out) :: ok
        real(sp) :: a4, b4
        real(qp) :: aq, bq
        integer(i8) :: iv
        integer :: ios
        ok = .false.
        v4 = 0
        vq = 0
        if (e <= 0) return
        select case (nodes(e)%kind)
        case (N_REAL)
            if (scan(nodes(e)%name, '_dDqQ') > 0) return
            read (nodes(e)%name, *, iostat=ios) v4
            if (ios /= 0) return
            read (nodes(e)%name, *, iostat=ios) vq
            ok = ios == 0
        case (N_INT)
            call int_value(e, iv, ok)
            v4 = real(iv, kind=sp)
            vq = real(iv, kind=qp)
        case (N_UNARY)
            if (nodes(e)%op /= OP_NEG .and. nodes(e)%op /= OP_PLUS) return
            call evaluate(nodes(e)%a, v4, vq, ok)
            if (nodes(e)%op == OP_NEG) then
                v4 = -v4
                vq = -vq
            end if
        case (N_BINARY)
            call evaluate(nodes(e)%a, a4, aq, ok)
            if (.not. ok) return
            call evaluate(nodes(e)%b, b4, bq, ok)
            if (.not. ok) return
            select case (nodes(e)%op)
            case (OP_ADD); v4 = a4 + b4; vq = aq + bq
            case (OP_SUB); v4 = a4 - b4; vq = aq - bq
            case (OP_MUL); v4 = a4*b4; vq = aq*bq
            case (OP_DIV)
                if (b4 == 0) then
                    ok = .false.
                    return
                end if
                v4 = a4/b4
                vq = aq/bq
            case default
                ok = .false.
            end select
        end select
    end subroutine evaluate

    function g15(x) result(s)
        real(dp), intent(in) :: x
        character(:), allocatable :: s
        character(40) :: buf
        integer :: k, e
        write (buf, '(g0.15)') x
        s = trim(adjustl(buf))
        ! (Without the zeros that end the digits: 0.333333333333333, 0.5.)
        e = scan(s, 'eE')
        if (e == 0) e = len(s) + 1
        if (index(s(1:e - 1), '.') == 0) return
        k = e - 1
        do while (k > 1 .and. s(k:k) == '0')
            k = k - 1
        end do
        if (s(k:k) == '.') k = k + 1
        s = s(1:k)//s(e:)
    end function g15

    !> The type t as Fortran names it: REAL(8), COMPLEX(4).
    function tname(t) result(s)
        type(tinfo_t), intent(in) :: t
        character(:), allocatable :: s
        if (t%ty == TT_COMPLEX) then
            s = 'COMPLEX('//int_str(int(t%kind, kind=i8))//')'
        else
            s = 'REAL('//int_str(int(t%kind, kind=i8))//')'
        end if
    end function tname

    !> The declaration of name in the scopes enclosing the statement (the
    !> innermost first), or 0.
    integer function find_decl(name) result(d)
        character(*), intent(in) :: name
        integer :: k, i, j, s
        do k = nscopes, 1, -1
            do i = 1, nkids(scopes(k))
                s = kid(scopes(k), i)
                if (nodes(s)%kind /= N_DECL) cycle
                do j = 1, nkids(s)
                    if (nodes(kid(s, j))%name == name) then
                        d = s
                        return
                    end if
                end do
            end do
        end do
        d = 0
    end function find_decl

    !> The CHARACTER length declaration d gives, if constant; else -1.
    integer function length_of(d) result(l)
        integer, intent(in) :: d
        l = -1
        if (d <= 0) return
        if (nodes(d)%op /= BASE_CHARACTER) return
        if (iand(nodes(d)%ival, int(DECL_LEN_STAR + DECL_LEN_COLON, kind=i8)) /= 0) return
        if (cfield(d) == 0) then
            l = 1
        else
            l = const_int(cfield(d))
        end if
    end function length_of

    !> The value of e if it is an INTEGER literal or a named constant whose
    !> value is one; else -1.
    recursive integer function const_int(e) result(v)
        integer, intent(in) :: e
        integer(i8) :: iv
        logical :: ok
        integer :: d, j, x
        v = -1
        if (e <= 0) return
        x = e
        if (nodes(x)%kind == N_KWARG) x = nodes(x)%a
        if (x <= 0) return
        if (nodes(x)%kind == N_INT) then
            call int_value(x, iv, ok)
            if (ok .and. iv >= 0 .and. iv < huge(v)) v = int(iv)
        else if (nodes(x)%kind == N_NAME) then
            d = find_decl(nodes(x)%name)
            if (d == 0) return
            if (iand(nodes(d)%ival, int(DECL_PARAMETER, kind=i8)) == 0) return
            do j = 1, nkids(d)
                if (nodes(kid(d, j))%name /= nodes(x)%name) cycle
                if (nodes(kid(d, j))%a == 0) return
                if (nodes(nodes(kid(d, j))%a)%kind == N_INT) v = const_int(nodes(kid(d, j))%a)
            end do
        end if
    end function const_int

    !> The CHARACTER length of the variable target x of an assignment (a
    !> whole variable, or an element of an array), if constant; else -1.
    integer function target_len(x) result(l)
        integer, intent(in) :: x
        integer :: d
        l = -1
        if (x <= 0) return
        if (ann(x)%ty /= TT_CHAR) return
        select case (nodes(x)%kind)
        case (N_NAME)
            l = length_of(find_decl(nodes(x)%name))
        case (N_CALL)
            ! (An element of an array; not a substring.)
            d = find_decl(nodes(x)%name)
            if (d == 0) return
            if (.not. is_array_decl(d, nodes(x)%name)) return
            l = length_of(d)
        end select
    end function target_len

    !> Whether declaration d declares name an array.
    logical function is_array_decl(d, name)
        integer, intent(in) :: d
        character(*), intent(in) :: name
        integer :: j
        is_array_decl = nodes(d)%b /= 0
        do j = 1, nkids(d)
            if (nodes(kid(d, j))%name == name .and. nodes(kid(d, j))%b /= 0) is_array_decl = .true.
        end do
    end function is_array_decl

    !> The length of CHARACTER expression e, if constant: a literal, a
    !> variable or constant of constant length, their concatenations; else
    !> -1.
    recursive integer function const_len(e) result(l)
        integer, intent(in) :: e
        integer :: x, a, b
        l = -1
        x = unparen(e)
        if (x <= 0) return
        if (ann(x)%ty /= TT_CHAR) return
        select case (nodes(x)%kind)
        case (N_STR)
            l = len(nodes(x)%name)
        case (N_NAME)
            l = length_of(find_decl(nodes(x)%name))
        case (N_BINARY)
            if (nodes(x)%op /= OP_CONCAT) return
            a = const_len(nodes(x)%a)
            b = const_len(nodes(x)%b)
            if (a >= 0 .and. b >= 0) l = a + b
        end select
    end function const_len

    !> A PRINT or WRITE n with a constant format, and items whose number is
    !> known: more items than the data edit descriptors of the format (which
    !> starts new records, format reversion), where all are scalars and the
    !> last record is left part filled (not '(a)' for several lines); or fewer,
    !> ending at a data edit descriptor (or group) of the format's top level,
    !> or inside a repeated one, that leaves a later one unreached (or the
    !> rest of the repeat count, which *(...) would not fix at a number).
    subroutine format_items(n)
        integer, intent(in) :: n
        character(:), allocatable :: msg
        integer :: at, i, j, depth, last
        integer(i8) :: total, nd, c, got
        logical :: scalars, tail
        if (nodes(n)%a <= 0) return
        if (nodes(nodes(n)%a)%kind /= N_STR) return
        if (nodes(n)%name == 'unformatted') return
        call parse_format(nodes(nodes(n)%a)%name, current_fmt, msg, at)
        if (len(msg) > 0 .or. .not. current_fmt%has_data) return
        total = 0
        scalars = .true.
        do i = 1, nkids(n)
            c = item_count(kid(n, i), scalars)
            if (c < 0) return
            total = total + c
        end do
        if (total == 0) return
        nd = data_count(1, current_fmt%ne)
        if (nd >= 0 .and. total > nd) then
            if (scalars .and. mod(total, max(nd, 1_i8)) /= 0) call warning(W_FORMAT_REVERSION, nodes(nodes(n)%a)%line, nodes(nodes(n)%a)%col, &
                                      'more output items ('//int_str(total)//') than data edit descriptors ('// &
                                      int_str(nd)//') in the format: format reversion writes the rest on new records')
            return
        end if
        ! The top-level descriptors and groups, until the items run out.
        got = 0
        j = 1
        do while (j <= current_fmt%ne)
            last = j
            if (current_fmt%e(j)%kind == ED_GSTART) then
                depth = 0
                do last = j, current_fmt%ne
                    if (current_fmt%e(last)%kind == ED_GSTART) depth = depth + 1
                    if (current_fmt%e(last)%kind == ED_GEND) depth = depth - 1
                    if (depth == 0) exit
                end do
            end if
            c = data_count(j, last)
            if (c < 0 .and. got < total) return
            ! (Also the items running out inside a repeat count or group,
            ! 2f8.3 with one left: the rest of it is not reached; at the end
            ! of the format, (10f8.3) for two items, an unlimited repeat,
            ! *(f8.3), says what is meant.)
            tail = .false.
            if (c > 0 .and. got < total .and. got + c > total) then
                tail = data_count(last + 1, current_fmt%ne) == 0
                got = total
            end if
            if (got >= total .and. c /= 0) then
                msg = ' output items'
                if (total == 1) msg = ' output item'
                if (tail) then
                    call warning(W_FORMAT_UNUSED, nodes(nodes(n)%a)%line, nodes(nodes(n)%a)%col, &
                                 int_str(total)//msg//', but the format''s last repeat count is larger: '// &
                                 'an unlimited repeat, *(...), writes as many as are given')
                else
                    call warning(W_FORMAT_UNUSED, nodes(nodes(n)%a)%line, nodes(nodes(n)%a)%col, &
                                 int_str(total)//msg//', but the format has more data edit descriptors: the '// &
                                 'rest of the format is not used')
                end if
                return
            end if
            if (c < 0) return
            got = got + c
            j = last + 1
        end do
    end subroutine format_items

    !> The output items item stands for, if known (a scalar, an array of
    !> constant shape, an implied DO with constant limits), COMPLEX ones
    !> counting twice; else -1. scalars is set false for an array or
    !> implied DO.
    recursive integer(i8) function item_count(item, scalars) result(c)
        integer, intent(in) :: item
        logical, intent(inout) :: scalars
        integer(i8) :: lo, hi, st, trips, each
        logical :: ok
        integer :: i
        c = -1
        if (item <= 0) return
        if (nodes(item)%kind == N_IMPLIED_DO) then
            scalars = .false.
            call int_value(nodes(item)%b, lo, ok)
            if (.not. ok) return
            call int_value(cfield(item), hi, ok)
            if (.not. ok) return
            st = 1
            if (dfield(item) > 0) then
                call int_value(dfield(item), st, ok)
                if (.not. ok .or. st == 0) return
            end if
            trips = max(0_i8, (hi - lo + st)/st)
            c = 0
            do i = 1, nkids(item)
                each = item_count(kid(item, i), scalars)
                if (each < 0) then
                    c = -1
                    return
                end if
                c = c + trips*each
            end do
            return
        end if
        select case (ann(item)%ty)
        case (TT_NONE, TT_DERIVED)
            return
        end select
        each = 1
        if (ann(item)%ty == TT_COMPLEX) each = 2
        if (ann(item)%rank == 0) then
            c = each
            return
        end if
        scalars = .false.
        trips = array_size(item)
        if (trips >= 0) c = each*trips
    end function item_count

    !> The size of array x if it is a whole array of constant shape; else -1.
    integer(i8) function array_size(x) result(s)
        integer, intent(in) :: x
        integer :: d, j, sh, b, lo, hi
        s = -1
        if (nodes(x)%kind /= N_NAME) return
        d = find_decl(nodes(x)%name)
        if (d == 0) return
        sh = nodes(d)%b
        do j = 1, nkids(d)
            if (nodes(kid(d, j))%name == nodes(x)%name .and. nodes(kid(d, j))%b /= 0) sh = nodes(kid(d, j))%b
        end do
        if (sh == 0) return
        if (nodes(sh)%ival == 1) return
        s = 1
        do j = 1, nkids(sh)
            b = kid(sh, j)
            if (nodes(b)%kind == N_RANGE) then
                if (nodes(b)%ival == 1 .or. nodes(b)%a == 0 .or. nodes(b)%b == 0) then
                    s = -1
                    return
                end if
                lo = const_int_signed(nodes(b)%a)
                hi = const_int_signed(nodes(b)%b)
                if (lo == -huge(lo) .or. hi == -huge(hi)) then
                    s = -1
                    return
                end if
            else
                lo = 1
                hi = const_int(b)
                if (hi < 0) then
                    s = -1
                    return
                end if
            end if
            s = s*max(0, hi - lo + 1)
        end do
    contains
        integer function const_int_signed(e) result(v)
            integer, intent(in) :: e
            integer(i8) :: iv
            logical :: ok
            call int_value(e, iv, ok)
            v = -huge(v)
            if (ok) then
                v = int(iv)
            else if (const_int(e) >= 0) then
                v = const_int(e)
            end if
        end function const_int_signed
    end function array_size

    !> The data edit descriptors of format items a to b of the last format
    !> parsed, counting repeats (groups too); -1 for an unlimited group.
    recursive integer(i8) function data_count(a, b) result(c)
        integer, intent(in) :: a, b
        integer :: j, last, depth
        integer(i8) :: inner
        type(format_t), pointer :: f
        c = 0
        f => current_fmt
        j = a
        do while (j <= b)
            select case (f%e(j)%kind)
            case (ED_DATA)
                c = c + f%e(j)%n
                j = j + 1
            case (ED_GSTART)
                depth = 0
                do last = j, b
                    if (f%e(last)%kind == ED_GSTART) depth = depth + 1
                    if (f%e(last)%kind == ED_GEND) depth = depth - 1
                    if (depth == 0) exit
                end do
                inner = data_count(j + 1, last - 1)
                if (inner < 0) then
                    c = -1
                    return
                end if
                if (inner > 0 .and. f%e(j)%n >= huge(1)/2) then
                    c = -1
                    return
                end if
                c = c + f%e(j)%n*inner
                j = last + 1
            case default
                j = j + 1
            end select
        end do
    end function data_count

    !> Field c of node n where it is a node (for an N_FUNCTION it is the
    !> prefix's base type, for an N_TYPEDEF and an N_USE a flag): else 0.
    integer function cfield(n)
        integer, intent(in) :: n
        cfield = nodes(n)%c
        select case (nodes(n)%kind)
        case (N_FUNCTION, N_TYPEDEF, N_USE)
            cfield = 0
        end select
    end function cfield

    ! ------------------------------------------------- shadowed module data

    !> -Wshadow for module m: a local variable or named constant of one of
    !> its procedures (or of their internal procedures) with the name of a
    !> variable or named constant of the module. The local declaration makes
    !> a new entity that hides the module's (F2018 19.5.1.4), so the
    !> procedure neither sees nor sets the module's: a copy left behind when
    !> COMMON became module variables, or a name chosen twice. Not a dummy
    !> argument or result, and not an internal procedure's local that hides
    !> one of its host procedure's, which is how it keeps a loop index of its
    !> own.
    subroutine shadowed_module(m)
        integer, intent(in) :: m
        integer :: i, u
        character(:), allocatable :: names
        names = ' '
        do i = 1, nkids(m)
            u = kid(m, i)
            if (nodes(u)%kind == N_DECL) call data_names(u, names)
        end do
        if (len_trim(names) == 0) return
        do i = 1, nkids(m)
            u = kid(m, i)
            if (nodes(u)%kind == N_FUNCTION) call shadowed_in(u, names, m)
        end do
    end subroutine shadowed_module

    !> Appends to names (" a b ") the data objects that declaration st
    !> declares: not procedures.
    subroutine data_names(st, names)
        integer, intent(in) :: st
        character(:), allocatable, intent(inout) :: names
        integer :: e
        if (nodes(st)%op == BASE_PROCEDURE) return
        if (iand(nodes(st)%ival, int(DECL_EXTERNAL, kind=i8)) /= 0) return
        do e = 1, nkids(st)
            names = names//nodes(kid(st, e))%name//' '
        end do
    end subroutine data_names

    !> The locals of procedure f that hide a data object of module m named
    !> in names, then those of its internal procedures, for which its own
    !> locals and dummies hide the module's.
    recursive subroutine shadowed_in(f, names, m)
        integer, intent(in) :: f, m
        character(*), intent(in) :: names
        character(:), allocatable :: mine, inner, nm, res, what, effect
        integer :: i, j, st, e, args
        args = nodes(f)%a
        res = nodes(f)%name
        if (nodes(f)%b > 0) res = nodes(nodes(f)%b)%name
        mine = ' '
        if (args > 0) then
            do j = 1, nkids(args)
                mine = mine//nodes(kid(args, j))%name//' '
            end do
        end if
        do i = 1, nkids(f)
            st = kid(f, i)
            if (nodes(st)%kind == N_CONTAINS) exit
            if (nodes(st)%kind /= N_DECL) cycle
            if (nodes(st)%op == BASE_PROCEDURE .or. iand(nodes(st)%ival, int(DECL_EXTERNAL, kind=i8)) /= 0) cycle
            do e = 1, nkids(st)
                nm = nodes(kid(st, e))%name
                if (index(mine, ' '//nm//' ') > 0 .or. nm == res .or. nm == nodes(f)%name) cycle
                if (index(names, ' '//nm//' ') > 0) then
                    if (module_constant(m, nm)) then
                        what = 'named constant'
                        effect = 'the procedure does not see its value'
                    else
                        what = 'variable'
                        effect = 'the procedure neither sees nor sets the module''s'
                    end if
                    call warning(W_SHADOW, nodes(kid(st, e))%line, nodes(kid(st, e))%col, '"'//nm//'" declared in "'// &
                                 nodes(f)%name//'" hides the '//what//' of that name of module "'//nodes(m)%name// &
                                 '": '//effect)
                end if
                mine = mine//nm//' '
            end do
        end do
        ! (Its internal procedures: the module's names it does not hide.)
        inner = ' '
        nm = adjustl(names)
        do while (len_trim(nm) > 0)
            j = index(nm, ' ')
            if (index(mine, ' '//nm(1:j - 1)//' ') == 0) inner = inner//nm(1:j - 1)//' '
            nm = adjustl(nm(j:))
        end do
        if (len_trim(inner) == 0) return
        do i = 1, nkids(f)
            st = kid(f, i)
            if (nodes(st)%kind /= N_CONTAINS) cycle
            do j = 1, nkids(st)
                if (nodes(kid(st, j))%kind == N_FUNCTION) call shadowed_in(kid(st, j), inner, m)
            end do
        end do
    end subroutine shadowed_in

    !> Whether module m declares name as a named constant.
    logical function module_constant(m, name) result(yes)
        integer, intent(in) :: m
        character(*), intent(in) :: name
        integer :: i, e, st
        yes = .false.
        do i = 1, nkids(m)
            st = kid(m, i)
            if (nodes(st)%kind /= N_DECL) cycle
            if (iand(nodes(st)%ival, int(DECL_PARAMETER, kind=i8)) == 0) cycle
            do e = 1, nkids(st)
                if (nodes(kid(st, e))%name == name) yes = .true.
            end do
        end do
    end function module_constant

    ! ------------------------------------------- unguarded OPTIONAL dummies

    !> -Wunguarded-optional for procedure f: each reference to one of its
    !> OPTIONAL dummy arguments where no enclosing test has found it present:
    !> the condition of an IF (or ELSE IF) or of a conditional expression, the
    !> first operand of .AND. or .OR., the mask of MERGE (the last three
    !> also reported by -Wshort-circuit and -Wmerge-guard), or an earlier IF of
    !> the same block that leaves it when the dummy is absent
    !> (`if (.not. present(b)) return`). A reference to an absent dummy is not
    !> allowed (F2018 15.5.2.12); sfort stops there at run time, but only on a
    !> run that omits it. Not references in PRESENT, nor the dummy passed to
    !> an OPTIONAL dummy of a procedure of the file, as a keyword or later
    !> argument of an intrinsic, or to a procedure of no known interface.
    !> Each dummy is reported once. A test through a variable
    !> (`have_b = present(b)`) is not followed, hence not in -Wall.
    subroutine unguarded_optional(f)
        integer, intent(in) :: f
        integer :: k, args
        character(:), allocatable :: nm
        args = nodes(f)%a
        if (args <= 0) return
        opt_names = ' '
        do k = 1, nkids(args)
            nm = nodes(kid(args, k))%name
            if (nm == '*') cycle
            if (iand(decl_bits(f, nm), int(DECL_OPTIONAL, kind=i8)) /= 0) opt_names = opt_names//nm//' '
        end do
        if (len_trim(opt_names) == 0) return
        opt_unit = f
        opt_warned = ' '
        call opt_block(f, ' ')
    end subroutine unguarded_optional

    !> The DECL_ bits of the declarations of name in unit f.
    integer(i8) function decl_bits(f, name) result(b)
        integer, intent(in) :: f
        character(*), intent(in) :: name
        integer :: q, st, e
        b = 0
        do q = 1, nkids(f)
            st = kid(f, q)
            if (nodes(st)%kind == N_CONTAINS) exit
            if (nodes(st)%kind /= N_DECL) cycle
            do e = 1, nkids(st)
                if (nodes(kid(st, e))%name == name) b = ior(b, nodes(st)%ival)
            end do
        end do
    end function decl_bits

    !> The statements of n in order, those found present by known (" b c "),
    !> to which an IF that leaves the block when one is absent adds it.
    recursive subroutine opt_block(n, known)
        integer, intent(in) :: n
        character(*), intent(in) :: known
        character(:), allocatable :: now
        integer :: i, s, arm, last
        now = known
        do i = 1, nkids(n)
            s = kid(n, i)
            if (nodes(s)%kind == N_CONTAINS) exit
            call opt_walk(s, now)
            if (nodes(s)%kind /= N_IF .or. nkids(s) /= 1) cycle
            arm = kid(s, 1)
            if (nodes(arm)%a <= 0 .or. nkids(arm) == 0) cycle
            last = kid(arm, nkids(arm))
            select case (nodes(last)%kind)
            case (N_RETURN, N_STOP, N_EXIT, N_CYCLE, N_GOTO)
                now = now//present_tested(nodes(arm)%a, .false.)
            end select
        end do
    end subroutine opt_block

    !> The dummies test t finds present when it is true (when_true) or false,
    !> as " b c ".
    function present_tested(t, when_true) result(s)
        integer, intent(in) :: t
        logical, intent(in) :: when_true
        character(:), allocatable :: s, names, v
        integer :: p
        names = ' '
        call tested(t, when_true, names)
        s = ' '
        do
            names = adjustl(names)
            if (len_trim(names) == 0) exit
            p = index(names, ' ')
            v = names(1:p - 1)
            names = names(p:)
            if (len(v) > 8) then
                if (v(len(v) - 7:) == ':present') s = s//v(1:len(v) - 8)//' '
            end if
        end do
    end function present_tested

    !> The references under n, those found present by known.
    recursive subroutine opt_walk(n, known)
        integer, intent(in) :: n
        character(*), intent(in) :: known
        character(:), allocatable :: now
        integer :: i, arm, c
        if (n <= 0 .or. n > size(nodes)) return
        select case (nodes(n)%kind)
        case (N_DECL, N_INTERFACE, N_FUNCTION, N_CONTAINS, N_USE, N_IMPLICIT_NONE, N_TYPEDEF, N_DATA, N_NAMELIST, &
              N_EQUIV, N_COMMON, N_ACCESS, N_ENUM_TYPE, N_ATTR)
        case (N_NAME)
            call opt_ref(nodes(n)%name, n, known)
        case (N_IF)
            now = known
            do i = 1, nkids(n)
                arm = kid(n, i)
                c = nodes(arm)%a
                if (c > 0) then
                    call opt_walk(c, now)
                    call opt_block(arm, now//present_tested(c, .true.))
                    now = now//present_tested(c, .false.)
                else
                    call opt_block(arm, now)
                end if
            end do
        case (N_COND)
            now = known
            do i = 1, nkids(n), 2
                if (i == nkids(n)) then
                    call opt_walk(kid(n, i), now)
                    exit
                end if
                c = kid(n, i)
                call opt_walk(c, now)
                call opt_walk(kid(n, i + 1), now//present_tested(c, .true.))
                now = now//present_tested(c, .false.)
            end do
        case (N_BINARY)
            call opt_walk(nodes(n)%a, known)
            if (nodes(n)%op == OP_AND) then
                call opt_walk(nodes(n)%b, known//present_tested(nodes(n)%a, .true.))
            else if (nodes(n)%op == OP_OR) then
                call opt_walk(nodes(n)%b, known//present_tested(nodes(n)%a, .false.))
            else
                call opt_walk(nodes(n)%b, known)
            end if
        case (N_CALL, N_CALL_STMT)
            call opt_call(n, known)
        case default
            call opt_walk(nodes(n)%a, known)
            call opt_walk(nodes(n)%b, known)
            call opt_walk(cfield(n), known)
            call opt_walk(dfield(n), known)
            call opt_block(n, known)
        end select
    end subroutine opt_walk

    !> A function reference, array element or section, or CALL n: its
    !> arguments, of which an OPTIONAL dummy given whole may be passed on
    !> absent to an OPTIONAL dummy.
    recursive subroutine opt_call(n, known)
        integer, intent(in) :: n
        character(*), intent(in) :: known
        character(:), allocatable :: name, kw
        integer :: i, x, f, ts, fs, mk
        logical :: intrinsic, array
        name = nodes(n)%name
        if (nodes(n)%kind == N_CALL .and. name == 'present') return
        if (nodes(n)%kind == N_CALL_STMT) call opt_walk(nodes(n)%a, known)
        ! (A dummy procedure called, or an element of an OPTIONAL array.)
        call opt_ref(name, n, known)
        if (nodes(n)%kind == N_CALL .and. name == 'merge' .and. nkids(n) == 3) then
            ts = kid(n, 1)
            fs = kid(n, 2)
            mk = kid(n, 3)
            do i = 1, 3
                x = kid(n, i)
                if (nodes(x)%kind /= N_KWARG) cycle
                select case (nodes(x)%name)
                case ('tsource'); ts = nodes(x)%a
                case ('fsource'); fs = nodes(x)%a
                case ('mask'); mk = nodes(x)%a
                end select
            end do
            ts = unkw(ts)
            fs = unkw(fs)
            mk = unkw(mk)
            call opt_walk(mk, known)
            call opt_walk(ts, known//present_tested(mk, .true.))
            call opt_walk(fs, known//present_tested(mk, .false.))
            return
        end if
        f = proc_named(name)
        intrinsic = is_intrinsic(name)
        ! (An array of the unit, whose subscripts are references.)
        array = declared(opt_unit, name) .or. index(opt_names, ' '//name//' ') > 0
        do i = 1, nkids(n)
            x = kid(n, i)
            kw = ''
            if (nodes(x)%kind == N_KWARG) then
                kw = nodes(x)%name
                x = nodes(x)%a
            end if
            if (x <= 0) cycle
            if (nodes(x)%kind == N_NAME .and. .not. array) then
                if (index(opt_names, ' '//nodes(x)%name//' ') > 0) then
                    if (passed_on(f, intrinsic, i, kw)) cycle
                end if
            end if
            call opt_walk(x, known)
        end do
    contains
        integer function unkw(y) result(z)
            integer, intent(in) :: y
            z = y
            if (z > 0) then
                if (nodes(z)%kind == N_KWARG) z = nodes(z)%a
            end if
        end function unkw
    end subroutine opt_call

    !> Whether a dummy given whole as argument i (keyword kw, or '') of
    !> procedure f (0 or -1 if none or not one of the file's) may be absent:
    !> the procedure's dummy there is OPTIONAL, an intrinsic's argument other
    !> than its first, or the interface is not known.
    logical function passed_on(f, intrinsic, i, kw) result(yes)
        integer, intent(in) :: f, i
        logical, intent(in) :: intrinsic
        character(*), intent(in) :: kw
        integer :: args, k
        character(:), allocatable :: dn
        yes = .true.
        if (f > 0) then
            args = nodes(f)%a
            if (args <= 0) return
            dn = ''
            if (len(kw) > 0) then
                dn = kw
            else if (i <= nkids(args)) then
                dn = nodes(kid(args, i))%name
            end if
            if (len(dn) == 0) return
            do k = 1, nkids(args)
                if (nodes(kid(args, k))%name == dn) then
                    yes = iand(decl_bits(f, dn), int(DECL_OPTIONAL, kind=i8)) /= 0
                    return
                end if
            end do
        else if (intrinsic) then
            yes = len(kw) > 0 .or. i > 1
        end if
    end function passed_on

    !> A reference to name at node at: reported if it is an OPTIONAL dummy
    !> not found present (known) and not reported yet.
    subroutine opt_ref(name, at, known)
        character(*), intent(in) :: name, known
        integer, intent(in) :: at
        if (index(opt_names, ' '//name//' ') == 0) return
        if (index(known, ' '//name//' ') > 0) return
        if (index(opt_warned, ' '//name//' ') > 0) return
        opt_warned = opt_warned//name//' '
        call warning(W_UNGUARDED_OPTIONAL, nodes(at)%line, nodes(at)%col, 'OPTIONAL dummy argument "'//name// &
                     '" is used where no test has found it present: if it is absent, the reference is an error; '// &
                     'test present('//name//') first')
    end subroutine opt_ref

    !> Field d of node n where it is a node (for an N_TYPEDEF a flag): else 0.
    integer function dfield(n)
        integer, intent(in) :: n
        dfield = nodes(n)%d
        if (nodes(n)%kind == N_TYPEDEF) dfield = 0
    end function dfield

end module sf_warnings
