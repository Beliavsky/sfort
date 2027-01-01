! SPDX-License-Identifier: MIT
!> Typing pass for backends. It runs on the tree as parsed, before the bytecode
!> compiler canonicalizes it (which splits structures into leaves), and
!> records for each expression node its type, kind and rank (ann). It also
!> decides which program units a backend can translate: a unit with a
!> construct or expression it cannot type yet is marked with the reason, and
!> the Fortran backend copies such a unit's source text instead.
!>
!> Units are tracked at the level a backend can replace one at a time: the
!> main program, each external procedure, each module procedure and each
!> module's specification part. An internal procedure belongs to its host.
module sf_typing
    use sf_base, only: i8, int_str, fixed_line, real_kind_for, int_kind_for, logical_kind_for, local_line
    use sf_ast
    use sf_gnu, only: gnu_standard_form, gnu_bitwise, gnu_function
    use sf_std, only: std_level, intrinsic_year, STANDARD_FUNCTIONS
    use sf_format, only: format_t, parse_format, data_edits_for
    use sf_source_info, only: scan_units, source_ref, source_literal, quoted, ENV_NAMES
    implicit none
    private
    public :: type_file, tinfo_t, ann, unit_ok, unit_why, unit_why_node, type_name_of, enum_count, moved, kwname
    public :: decl_type_text, kind_text, lower_bound_one, set_library_units, arg_busy
    public :: inst_t, insts, ninst, decl_inst, pdt_ref
    public :: typing_implicit, typing_undefined, implicit_none_for, implicit_none_unstated, implicit_declarations, why_t, unit_const_int, dummy_in, dummy_out, dummy_inout
    public :: names_procedure, external_why, local_variable, dummy_procedure, file_procedure, outer_variable
    public :: dummy_maybe_inout, copyable_dummy, arg_fixed, arg_definable, dummy_intent_declared, dummy_fixed, assumable_dummy, name_tinfo, implicit_proc, optional_keywords, intrinsic_keyword
    !> What the calls of the file pass for dummy procedures of its external
    !> procedures, one entry per call and position: the procedure called
    !> (pe_p, a node) and the dummy's position (pe_j); what is passed
    !> (pe_kind): 1 an external procedure of the file (pe_q, its node), 2 a
    !> dummy procedure of the calling procedure (pe_q, that procedure, and
    !> pe_qj the dummy's position), 3 something else; pe_e, the call.
    integer, allocatable, public :: pe_p(:), pe_j(:), pe_kind(:), pe_q(:), pe_qj(:), pe_e(:)
    integer, public :: npe = 0

    integer, parameter, public :: TT_NONE = 0, TT_INT = 1, TT_REAL = 2, TT_COMPLEX = 3, TT_LOGICAL = 4, &
                                  TT_CHAR = 5, TT_DERIVED = 6, TT_PROC = 7
    !> What an N_CALL references (tinfo_t callee): an array element, substring
    !> or structure constructor; an intrinsic function; a statement function;
    !> another procedure, which may define its actual arguments.
    integer, parameter, public :: CALLEE_NONE = 0, CALLEE_INTRINSIC = 1, CALLEE_STMT_FN = 2, CALLEE_PROC = 3

    type :: tinfo_t
        integer :: ty = TT_NONE, kind = 0, rank = 0
        !> `TT_DERIVED`: the type's name, and its symbol (so that a structure
        !> imported without its type still has one).
        character(:), allocatable :: dt
        integer :: dts = 0
        !> An enumerator (a constant of an enumeration type): its ordinal.
        integer :: ord = 0
        !> A type parameter inquiry (x%n): its value.
        logical :: inquiry = .false.
        integer(i8) :: pval = 0
        !> A CALL of an intrinsic that gfortran does not have yet (TOKENIZE),
        !> which the backend supplies (sfort_tokenize).
        logical :: helper = .false.
        !> A BOZ constant that takes the type of what it is assigned to (or
        !> initializes, or is an item of a typed array constructor), F2023:
        !> the backend writes INT(z'..', KIND=k) or REAL.
        logical :: boz_wrap = .false.
        !> A PRINT or WRITE whose constant format has AT edit descriptors
        !> (F2023), which gfortran lacks: the backend writes A, and trims
        !> each CHARACTER item (an array's elements through a temporary).
        logical :: at_lower = .false.
        !> (Such an item: written trimmed.)
        logical :: at_trim = .false.
        !> A reference to a generic procedure (a function, a CALL, an
        !> operator): the specific procedure it resolves to, for the
        !> backend's pruning of unused procedures.
        character(:), allocatable :: specific
        !> An N_CALL: what it references (CALLEE_NONE ...), for the backend's
        !> test of whether a variable is ever defined.
        integer :: callee = CALLEE_NONE
        !> An N_CALL or N_CALL_STMT of a procedure with an explicit interface
        !> (a module or internal procedure, an interface body; the specific
        !> of a generic): its N_FUNCTION node, whose dummies name the
        !> arguments; else 0.
        integer :: proc = 0
        !> A reference of PROCEDURE_NAME or SOURCE_FILE (F2028) whose
        !> CONTEXT is known only at run time: the Fortran text the backend
        !> writes for it (references with their values known become
        !> literals in the tree).
        character(:), allocatable :: env_text
    end type tinfo_t

    !> An instance of a parameterized derived type (its TYPE definition node,
    !> the parameters' values), which the Fortran backend writes as a derived
    !> type of its own, named key, with the values in place of the parameters.
    type :: inst_t
        integer :: node = 0
        character(:), allocatable :: key
        integer(i8), allocatable :: vals(:)
    end type inst_t

    !> What a symbol is.
    !> W_EXT: an EXTERNAL procedure of unknown kind (a function only when
    !> typed); W_GENERIC: a generic name, operator or assignment, whose
    !> interface block is pnode (specific procedures are its N_NAME kids,
    !> found from scope inner).
    integer, parameter :: W_VAR = 1, W_PARAM = 2, W_FUNC = 3, W_SUB = 4, W_TYPE = 5, W_MODULE = 6, &
                          W_GENERIC = 7, W_EXT = 8, W_NAMELIST = 9

    type :: tsym_t
        character(:), allocatable :: name
        type(tinfo_t) :: t
        integer :: scope = 0, what = 0
        !> A named INTEGER constant's value, for kind expressions.
        logical :: known = .false.
        integer(i8) :: value = 0
        !> Such a constant named as a kind (real(wp), 1.0_wp, int(n, wp)), of
        !> which types (a sum of KIND_FOR): the backend spells kinds of that
        !> value and type with it (kind_text).
        integer :: as_kind = 0
        logical :: elemental = .false.
        !> `W_FUNC`: a statement function.
        logical :: stmt_fn = .false.
        !> `W_TYPE`: the scope of its components; W_MODULE: the module's scope;
        !> W_FUNC, W_SUB: the procedure's scope; W_GENERIC: the scope it is
        !> declared in.
        integer :: inner = 0
        !> W_FUNC, W_SUB: the procedure's node (for its dummies); W_GENERIC:
        !> the interface block.
        integer :: pnode = 0
        !> W_TYPE of an enumeration type (F2023): its number of enumerators.
        integer :: enum_n = 0
        !> An ALLOCATABLE variable or component.
        logical :: alloc = .false.
        !> PROCEDURE_NAME, SOURCE_FILE or SOURCE_LINE of ISO_FORTRAN_ENV
        !> (an ENV_ code of sf_source_info), else 0.
        integer :: env_fn = 0
        !> `W_TYPE`: a parameterized derived type (not an instance); for an
        !> instance, the scope holding its type parameters as constants.
        logical :: pdt = .false.
        integer :: tpscope = 0
        !> W_VAR, W_PARAM: the N_DECL declaring it (kept by USE association,
        !> for TYPEOF of a CHARACTER entity of a module: its length).
        integer :: dnode = 0
        !> Accessed by USE association: a copy of a module's entity.
        logical :: used = .false.
    end type tsym_t

    ! The annotations, by node.
    type(tinfo_t), allocatable :: ann(:)
    !> By unit node: whether it can be translated, and if not why (the node
    !> that could not be, for its line and column).
    logical, allocatable :: unit_ok(:)
    type :: why_t
        character(:), allocatable :: s
    end type why_t
    type(why_t), allocatable :: whys(:)
    !> The calls of the file (N_CALL, N_CALL_STMT), each with the scope it
    !> is in, and by external procedure (its node) why the backend cannot
    !> put it in a module (check_file_calls), unallocated if it can.
    integer, allocatable :: pcall_node(:), pcall_scope(:)
    integer :: npcall = 0
    !> By call: whether a copy of an argument can be assigned just before
    !> its statement (a CALL statement; a function reference in an
    !> assignment, a PRINT item or a CALL's argument, hoist_ok, not in an
    !> implied DO, which may call it again).
    logical, allocatable :: pcall_copyok(:)
    !> The implied DOs being typed.
    integer :: implied_depth = 0
    type(why_t), allocatable :: ext_why(:)
    !> The DO variables of the loops being typed (|i|j|), and by call the
    !> positions of its actual arguments that are among them (|2|), which
    !> may not be changed there; by external procedure, the positions of
    !> its dummies some call passes a value that cannot be changed (a
    !> constant, an expression, or such a DO variable), for
    !> dummy_maybe_inout.
    character(:), allocatable :: active_do
    type(why_t), allocatable :: pcall_busy(:), fixed_args(:)
    !> By call whose arguments can be copied (pcall_copyok): the positions
    !> of its actual arguments that cannot be changed (as fixed_args),
    !> '|1|3|' (arg_fixed). By external procedure: the positions of its
    !> dummies some call passes such a value where no copy can be made.
    type(why_t), allocatable :: call_fixed(:), nocopy_args(:)
    integer, allocatable :: unit_why_node(:)
    !> A structure constructor assigned to a variable, with an unallocated
    !> ALLOCATABLE variable possible for an ALLOCATABLE component (which
    !> gfortran and ifx get wrong): by argument node, moved when the argument
    !> is to be assigned after the constructor, only if allocated, and kwname
    !> the component each positional argument is for (the constructor is then
    !> written with keywords).
    logical, allocatable :: moved(:)
    type(why_t), allocatable :: kwname(:)
    type(inst_t), allocatable :: insts(:)
    integer :: ninst = 0
    !> By node: an N_DECL of a parameterized type, its instance (insts); a name
    !> in an access statement or USE list that is a parameterized type, its
    !> TYPE definition (to be replaced by the names of its instances).
    integer, allocatable :: decl_inst(:), pdt_ref(:)

    !> The types a kind name is used with (tsym_t%as_kind): INTEGER, REAL
    !> or COMPLEX, LOGICAL.
    integer, parameter :: KIND_FOR_INT = 1, KIND_FOR_REAL = 2, KIND_FOR_LOGICAL = 4

    type(tsym_t), allocatable :: syms(:)
    integer :: nsym = 0
    !> The index of syms by scope and name (see find_in): a hash table of
    !> chains of entries, each the number of a symbol. An entry whose symbol
    !> has since been renamed is skipped; symbols nsym_indexed+1..nsym are
    !> not indexed yet.
    integer, allocatable :: sym_head(:), sym_ent(:), sym_next(:)
    integer :: nsym_ent = 0, nsym_indexed = 0
    integer, allocatable :: parent_of(:)
    integer :: nscope = 0

    !> Implicit typing, as the compiler applies it (--implicit-typing, given
    !> by the driver; files in fixed form; IMPLICIT statements, and IMPLICIT
    !> NONE): by scope, imp_state 0 to follow the host, 1 for none, 2 for
    !> implicit typing, and the types IMPLICIT gave letters (TT_NONE for the
    !> default rule); scope_node, the unit a scope is of (0 for others). The
    !> names typed so are declared in the backend's output (implicit_decl,
    !> symbols), each unit given IMPLICIT NONE.
    logical :: typing_implicit = .false.
    !> Whether a CALL of a subroutine no file defines is of an external
    !> procedure that the program using the code supplies (--allow-undefined).
    logical :: typing_undefined = .false.
    !> The Fortran backend: REAL and COMPLEX of the kind of DOUBLE PRECISION
    !> written with kind dp, of the module sfort_kinds (kind_text), rather
    !> than DOUBLE PRECISION, REAL(8) or real64 (`--double-precision=keep`
    !> turns it off).
    logical, public :: dp_kinds = .true.
    integer, allocatable :: imp_state(:), imp_ty(:, :), imp_kind(:, :), scope_node(:)
    integer, allocatable :: implicit_decl(:)
    integer :: nimplicit = 0
    !> External functions referenced where implicit typing applies (the unit's
    !> scope, the function's symbol): the output declares them, TYPE, EXTERNAL,
    !> since its IMPLICIT NONE leaves them no type (gfortran finds the type
    !> of one defined in the same file only without a type prefix).
    integer, allocatable :: ext_ref_scope(:), ext_ref_id(:)
    integer, allocatable :: uscope(:)
    !> The unit whose status failures change, and the scope being typed.
    integer :: cur_top = 0, cur_scope = 0
    !> While the expressions of an assignment, CALL or PRINT are typed: a
    !> conditional expression with array alternatives can be computed before
    !> the statement (see sf_emit_fortran), not elsewhere.
    logical :: hoist_ok = .false.
    !> Inside WHERE or FORALL, whose bodies hold only assignments: no.
    integer :: no_hoist = 0
    !> Labels of the unit being checked (a repeated one cannot be re-emitted
    !> from nested DO loops that shared it).
    integer, allocatable :: labels(:)
    integer :: nlabels = 0
    !> The file's root node (its units).
    integer :: file_root = 0
    !> By node: a unit of a library file (--library-module), which sees the
    !> program's procedures as the library written alone does, not at all
    !> (set_library_units).
    logical, allocatable :: lib_part(:)
    !> dummy_in's results by procedure node and dummy: 1 while being found
    !> (a call cycle: taken as changed), 2 changed, 3 not.
    integer, allocatable :: din_proc(:), din_state(:)
    type(why_t), allocatable :: din_name(:)
    !> The last reference to a generic resolved (see store_ann).
    integer :: spec_src = 0

contains

    !> The keyword for argument pos, x, of a reference to intrinsic nm given
    !> by position, where it is an optional argument that names what it is
    !> (DIM, KIND, MASK, BACK, NCOPIES, BOUNDARY), or one after such an
    !> argument (all after a keyword need keywords): sum(a, dim=1),
    !> int(x, kind=8), index(s, t, back=.true.). Else ''. mask_first: a
    !> MASK given second (sum(a, m), maxloc(a, m)), by which the later
    !> positions are those of that form; set here.
    function intrinsic_keyword(nm, pos, x, mask_first) result(kw)
        character(*), intent(in) :: nm
        integer, value :: pos, x
        logical, intent(inout) :: mask_first
        character(:), allocatable :: kw
        logical :: lg
        kw = ''
        lg = .false.
        if (x <= size(ann)) lg = ann(x)%ty == TT_LOGICAL
        select case (nm)
        case ('sum', 'product', 'maxval', 'minval', 'iall', 'iany', 'iparity')
            if (pos == 2) then
                kw = trim(merge('mask', 'dim ', lg))
            else if (pos == 3) then
                kw = 'mask'
            end if
        case ('maxloc', 'minloc')
            if (pos == 2) mask_first = lg
            if (mask_first) then
                kw = pick(['    ', 'mask', 'kind', 'back'])
            else
                kw = pick(['    ', 'dim ', 'mask', 'kind', 'back'])
            end if
        case ('findloc')
            if (pos == 3) mask_first = lg
            if (mask_first) then
                kw = pick(['    ', '    ', 'mask', 'kind', 'back'])
            else
                kw = pick(['    ', '    ', 'dim ', 'mask', 'kind', 'back'])
            end if
        case ('all', 'any', 'parity', 'norm2')
            kw = pick(['    ', 'dim '])
        case ('count', 'size', 'lbound', 'ubound', 'lcobound', 'ucobound')
            kw = pick(['    ', 'dim ', 'kind'])
        case ('shape', 'int', 'real', 'nint', 'aint', 'anint', 'ceiling', 'floor', 'logical', 'achar', 'char', &
              'iachar', 'ichar', 'len', 'len_trim', 'maskl', 'maskr')
            kw = pick(['    ', 'kind'])
        case ('cmplx')
            kw = pick(['    ', '    ', 'kind'])
        case ('index', 'scan', 'verify')
            kw = pick(['    ', '    ', 'back', 'kind'])
        case ('cshift')
            kw = pick(['    ', '    ', 'dim '])
        case ('eoshift')
            kw = pick(['        ', '        ', 'boundary', 'dim     '])
        case ('spread')
            kw = pick(['       ', 'dim    ', 'ncopies'])
        end select
    contains
        !> Of the keywords ks, by position, that of pos ('' past them).
        function pick(ks) result(k)
            character(*), intent(in) :: ks(:)
            character(:), allocatable :: k
            k = ''
            if (pos <= size(ks)) k = trim(ks(pos))
        end function pick
    end function intrinsic_keyword

    ! ------------------------------------------------------------------ driver
    !> The Fortran backend: type the whole program root, first the modules and
    !> the signatures of the external procedures (so that any unit can refer to
    !> them), then the bodies; a unit the backend cannot translate is marked in
    !> unit_ok, with the reason.
    subroutine type_file(root)
        integer, value :: root
        integer :: i, u, j, k, c
        file_root = root
        call scan_units(root)
        if (allocated(din_proc)) deallocate (din_proc, din_state, din_name)
        allocate (din_proc(0), din_state(0), din_name(0))
        if (allocated(ann)) deallocate (ann)
        if (allocated(unit_ok)) deallocate (unit_ok, whys, unit_why_node)
        allocate (ann(size(nodes)), unit_ok(size(nodes)), whys(size(nodes)), unit_why_node(size(nodes)))
        unit_ok = .true.
        unit_why_node = 0
        if (allocated(moved)) deallocate (moved, kwname, decl_inst, pdt_ref)
        allocate (moved(size(nodes)), kwname(size(nodes)), decl_inst(size(nodes)), pdt_ref(size(nodes)))
        moved = .false.
        decl_inst = 0
        pdt_ref = 0
        if (allocated(insts)) deallocate (insts)
        allocate (insts(8))
        ninst = 0
        if (allocated(uscope)) deallocate (uscope)
        allocate (uscope(size(nodes)))
        uscope = 0
        if (allocated(syms)) deallocate (syms)
        allocate (syms(256))
        nsym = 0
        if (allocated(sym_head)) deallocate (sym_head, sym_ent, sym_next)
        nsym_ent = 0
        nsym_indexed = 0
        if (allocated(parent_of)) deallocate (parent_of)
        allocate (parent_of(64))
        nscope = 0
        if (allocated(imp_state)) deallocate (imp_state, imp_ty, imp_kind, scope_node)
        nimplicit = 0
        if (allocated(ext_ref_scope)) deallocate (ext_ref_scope, ext_ref_id)
        allocate (ext_ref_scope(0), ext_ref_id(0))
        if (allocated(pcall_node)) deallocate (pcall_node, pcall_scope, pcall_busy, pcall_copyok)
        allocate (pcall_node(64), pcall_scope(64), pcall_busy(64), pcall_copyok(64))
        npcall = 0
        active_do = '|'
        if (allocated(ext_why)) deallocate (ext_why)
        if (allocated(fixed_args)) deallocate (fixed_args)
        if (allocated(call_fixed)) deallocate (call_fixed)
        if (allocated(nocopy_args)) deallocate (nocopy_args)
        allocate (labels(64))
        nlabels = 0
        i = new_scope(0)     ! the file's scope
        ! Modules and the signatures of external procedures first, so that any
        ! unit can refer to them; then the bodies.
        do i = 1, nkids(root)
            u = kid(root, i)
            select case (nodes(u)%kind)
            case (N_MODULE)
                call setup_module(u)
            case (N_FUNCTION)
                cur_top = u
                call setup_procedure(u, 1)
            end select
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            select case (nodes(u)%kind)
            case (N_MODULE)
                do j = 1, nkids(u)
                    if (nodes(kid(u, j))%kind == N_FUNCTION) call type_unit_body(kid(u, j), kid(u, j))
                end do
                ! A submodule's USE of a module that comes after the module:
                ! merged, it would make a cycle, so both are copied as written.
                do j = 1, nkids(u)
                    if (nodes(kid(u, j))%kind /= N_FUNCTION) cycle
                    if (iand(nodes(kid(u, j))%ival, int(FN_FROMSUB, kind=i8)) == 0) cycle
                    do k = 1, nkids(kid(u, j))
                        c = kid(kid(u, j), k)
                        if (nodes(c)%kind /= N_USE .or. nodes(c)%c /= 1) cycle
                        if (.not. later_module(nodes(c)%name, i)) cycle
                        if (.not. unit_ok(u)) cycle
                        unit_ok(u) = .false.
                        whys(u)%s = 'a submodule uses module "'//nodes(c)%name//'", which comes after it'
                        unit_why_node(u) = c
                    end do
                end do
                ! A procedure from a submodule that cannot be translated: the
                ! module and its submodules are copied as written (its text,
                ! MODULE PROCEDURE f, is only valid in its submodule).
                do j = 1, nkids(u)
                    if (nodes(kid(u, j))%kind /= N_FUNCTION) cycle
                    if (iand(nodes(kid(u, j))%ival, int(FN_FROMSUB, kind=i8)) == 0) cycle
                    if (unit_ok(kid(u, j)) .or. .not. unit_ok(u)) cycle
                    unit_ok(u) = .false.
                    whys(u)%s = 'procedure "'//nodes(kid(u, j))%name//'" of a submodule: '//whys(kid(u, j))%s
                    unit_why_node(u) = unit_why_node(kid(u, j))
                end do
            case (N_FUNCTION)
                call type_unit_body(u, u)
            case (N_PROGRAM)
                cur_top = u
                syms_scope_of_program: block
                    integer :: s
                    s = new_scope(1)
                    call proc_scope_set(u, s)
                    cur_scope = s
                    call declare_spec(u, s)
                    call setup_internals(u, s)
                end block syms_scope_of_program
                call type_unit_body(u, u)
            end select
        end do
        deallocate (labels)
        call check_file_calls()
    contains
        !> Whether module name is defined after unit number i of the file.
        logical function later_module(name, i) result(yes)
            character(*), intent(in) :: name
            integer, value :: i
            integer :: q
            yes = .false.
            do q = i + 1, nkids(root)
                if (nodes(kid(root, q))%kind == N_MODULE .and. nodes(kid(root, q))%name == name) yes = .true.
            end do
        end function later_module
    end subroutine type_file

    !> Kind expression e of a value of type ty names a constant (real(wp),
    !> int(n, kind=wp)): it is marked as a kind name for that type.
    subroutine note_kind_name(e, s, ty)
        integer, value :: e, s, ty
        integer :: x, id
        x = e
        if (nodes(x)%kind == N_KWARG) x = nodes(x)%a
        if (x == 0) return
        if (nodes(x)%kind /= N_NAME) return
        id = lookup(nodes(x)%name, s)
        if (id > 0) syms(id)%as_kind = ior(syms(id)%as_kind, kind_for(ty))
    end subroutine note_kind_name

    !> The KIND_FOR bit of type ty (0 for one without kind names).
    integer function kind_for(ty)
        integer, value :: ty
        select case (ty)
        case (TT_INT); kind_for = KIND_FOR_INT
        case (TT_REAL, TT_COMPLEX); kind_for = KIND_FOR_REAL
        case (TT_LOGICAL); kind_for = KIND_FOR_LOGICAL
        case default; kind_for = 0
        end select
    end function kind_for

    !> The type-spec of intrinsic type t for a declaration the backend writes
    !> in unit u (a temporary, a name typed implicitly), its kind spelled as
    !> kind_text gives it; iso, as there.
    function decl_type_text(t, u, iso) result(s)
        type(tinfo_t), intent(in) :: t
        integer, value :: u
        character(:), allocatable, intent(out) :: iso
        character(:), allocatable :: s, k
        iso = ''
        select case (t%ty)
        case (TT_INT); s = 'integer'
        case (TT_REAL); s = 'real'
        case (TT_COMPLEX); s = 'complex'
        case (TT_LOGICAL); s = 'logical'
        case (TT_CHAR); s = 'character'
            return
        case (TT_DERIVED); s = 'type('//t%dt//')'
            return
        case default; s = '?'
            return
        end select
        k = kind_text(t%ty, t%kind, u, iso)
        if (len(k) > 0) s = s//'(kind='//k//')'
    end function decl_type_text

    !> Whether named constant id is defined as the kind of a complex literal,
    !> kind((1d0, 1d0)).
    logical function complex_kind_def(id) result(yes)
        integer, value :: id
        integer :: u, q, d, e, x
        yes = .false.
        u = scope_node(syms(id)%scope)
        if (u <= 0) return
        do q = 1, nkids(u)
            d = kid(u, q)
            if (nodes(d)%kind /= N_DECL) cycle
            do e = 1, nkids(d)
                if (nodes(kid(d, e))%name /= syms(id)%name) cycle
                x = nodes(kid(d, e))%a
                if (x <= 0) return
                if (nodes(x)%kind /= N_CALL .or. nodes(x)%name /= 'kind' .or. nkids(x) /= 1) return
                yes = nodes(kid(x, 1))%kind == N_CPLX
                return
            end do
        end do
    end function complex_kind_def

    !> Kind k of intrinsic type ty (TT_INT, ...) as the backend writes it in
    !> unit u, so that no kind is a bare number: '' for the default kind
    !> (the type alone says it); else a named constant of that value the
    !> source uses as a kind, visible in u (wp); else the constant of
    !> ISO_FORTRAN_ENV (int8 to int64, real32, real64, real128), returned in
    !> iso as well when u must USE it ('' when it is visible already); the
    !> number only where neither can be (a LOGICAL kind, or a name another
    !> entity has).
    function kind_text(ty, k, u, iso) result(s)
        integer, value :: ty, k, u
        character(:), allocatable, intent(out) :: iso
        character(:), allocatable :: s, nm
        integer :: sc, sc0, id, pass
        iso = ''
        s = ''
        if (k == 4 .and. ty /= TT_CHAR) return
        if (ty == TT_CHAR .and. k == 1) return
        s = int_str(int(k, kind=i8))
        sc0 = 0
        if (u > 0 .and. u <= size(uscope)) sc0 = uscope(u)
        if (sc0 == 0) return
        ! (A REAL kind by a name not defined from a complex literal, ck =
        ! kind((1d0, 1d0)), where the scope has one, and the reverse.)
        sc = sc0
        do while (sc > 0)
            do pass = 1, 2
                do id = 1, nsym
                    if (syms(id)%scope /= sc .or. .not. syms(id)%known) cycle
                    if (iand(syms(id)%as_kind, kind_for(ty)) == 0) cycle
                    if (syms(id)%value /= k) cycle
                    if (lookup(syms(id)%name, sc0) /= id) cycle
                    if (pass == 1 .and. (ty == TT_REAL .or. ty == TT_COMPLEX)) then
                        if (complex_kind_def(id) .neqv. ty == TT_COMPLEX) cycle
                    end if
                    s = syms(id)%name
                    return
                end do
            end do
            sc = parent_of(sc)
        end do
        nm = ''
        select case (ty)
        case (TT_INT)
            select case (k)
            case (1); nm = 'int8'
            case (2); nm = 'int16'
            case (8); nm = 'int64'
            end select
        case (TT_REAL, TT_COMPLEX)
            select case (k)
            case (8); nm = 'real64'
            case (16); nm = 'real128'
            end select
        end select
        if (len(nm) == 0) return
        ! (Double precision: dp of sfort_kinds, as sfort_dp where the unit
        ! has another dp; iso is then "module:name".)
        if (nm == 'real64' .and. dp_kinds) then
            id = lookup('dp', sc0)
            if (id == 0) then
                s = 'dp'
                iso = 'sfort_kinds:dp'
            else if (syms(id)%what == W_PARAM .and. syms(id)%known .and. syms(id)%value == k) then
                s = 'dp'
            else
                s = 'sfort_dp'
                iso = 'sfort_kinds:sfort_dp => dp'
            end if
            return
        end if
        id = lookup(nm, sc0)
        if (id > 0) then
            ! (Visible already, from ISO_FORTRAN_ENV or as another entity.)
            if (syms(id)%known .and. syms(id)%value == k) s = nm
            return
        end if
        s = nm
        iso = nm
    end function kind_text

    !> Whether variable name, as used in unit u, is an array whose first
    !> dimension starts at 1 as declared (explicit shape, x(n) or x(1:n)):
    !> x(1) is then its first element. False where that is not sure (another
    !> entity of the name in a scope inside u, such as a BLOCK's).
    logical function lower_bound_one(name, u) result(yes)
        character(*), intent(in) :: name
        integer, value :: u
        integer :: sc0, id, j, k, d, sh, e, sc
        yes = .false.
        if (u <= 0 .or. u > size(uscope)) return
        sc0 = uscope(u)
        if (sc0 == 0) return
        id = lookup(name, sc0)
        if (id == 0) return
        if (syms(id)%what /= W_VAR .or. syms(id)%dnode == 0) return
        do k = 1, nsym
            if (k == id .or. syms(k)%name /= name) cycle
            sc = syms(k)%scope
            do while (sc > 0)
                if (sc == sc0) return
                sc = parent_of(sc)
            end do
        end do
        d = syms(id)%dnode
        if (nodes(d)%kind /= N_DECL) return
        sh = nodes(d)%b
        do j = 1, nkids(d)
            e = kid(d, j)
            if (nodes(e)%kind /= N_ENTITY .or. nodes(e)%name /= name) cycle
            if (nodes(e)%b /= 0) sh = nodes(e)%b
        end do
        if (sh == 0) return
        if (nodes(sh)%kind /= N_SHAPE .or. nkids(sh) == 0) return
        e = kid(sh, 1)
        if (nodes(e)%kind /= N_RANGE) then
            yes = .true.
        else if (nodes(e)%a /= 0 .and. nodes(e)%b /= 0) then
            if (nodes(nodes(e)%a)%kind == N_INT) yes = trim(nodes(nodes(e)%a)%name) == '1'
        end if
    end function lower_bound_one

    function type_name_of(t) result(s)
        type(tinfo_t), intent(in) :: t
        character(:), allocatable :: s
        select case (t%ty)
        case (TT_INT); s = 'integer('//int_str(int(t%kind, kind=i8))//')'
        case (TT_REAL); s = 'real('//int_str(int(t%kind, kind=i8))//')'
        case (TT_COMPLEX); s = 'complex('//int_str(int(t%kind, kind=i8))//')'
        case (TT_LOGICAL); s = 'logical('//int_str(int(t%kind, kind=i8))//')'
        case (TT_CHAR); s = 'character'
        case (TT_DERIVED); s = 'type('//t%dt//')'
        case default; s = '?'
        end select
        if (t%rank > 0) s = s//', rank '//int_str(int(t%rank, kind=i8))
    end function type_name_of

    ! ------------------------------------------------------------------ status
    subroutine fail(n, why)
        integer, value :: n
        character(*), intent(in) :: why
        if (cur_top == 0) return
        if (.not. unit_ok(cur_top)) return
        unit_ok(cur_top) = .false.
        whys(cur_top)%s = why
        unit_why_node(cur_top) = n
    end subroutine fail

    function unit_why(u) result(s)
        integer, value :: u
        character(:), allocatable :: s
        s = ''
        if (allocated(whys(u)%s)) s = whys(u)%s
    end function unit_why

    ! ------------------------------------------------------------------ scopes
    integer function new_scope(parent) result(s)
        integer, value :: parent
        integer, allocatable :: tmp(:)
        if (nscope == size(parent_of)) then
            allocate (tmp(2*nscope))
            tmp(1:nscope) = parent_of(1:nscope)
            call move_alloc(tmp, parent_of)
        end if
        nscope = nscope + 1
        s = nscope
        parent_of(s) = parent
        call grow_scope_arrays(s)
        imp_state(s) = 0
        imp_ty(:, s) = TT_NONE
        imp_kind(:, s) = 0
        scope_node(s) = 0
    end function new_scope

    subroutine grow_scope_arrays(s)
        integer, value :: s
        integer, allocatable :: t1(:), t2(:, :), t3(:, :), t4(:)
        integer :: n
        if (.not. allocated(imp_state)) then
            allocate (imp_state(64), imp_ty(26, 64), imp_kind(26, 64), scope_node(64))
        end if
        if (s <= size(imp_state)) return
        n = 2*size(imp_state)
        allocate (t1(n), t2(26, n), t3(26, n), t4(n))
        t1(1:size(imp_state)) = imp_state
        t2(:, 1:size(imp_state)) = imp_ty
        t3(:, 1:size(imp_state)) = imp_kind
        t4(1:size(imp_state)) = scope_node
        call move_alloc(t1, imp_state)
        call move_alloc(t2, imp_ty)
        call move_alloc(t3, imp_kind)
        call move_alloc(t4, scope_node)
    end subroutine grow_scope_arrays

    !> Whether implicit typing applies in scope s.
    logical function implicit_on(s) result(yes)
        integer, value :: s
        integer :: sc
        yes = typing_implicit
        sc = s
        do while (sc > 0)
            if (imp_state(sc) /= 0) then
                yes = imp_state(sc) == 2
                return
            end if
            sc = parent_of(sc)
        end do
    end function implicit_on

    !> The implicit type of name in scope s: given by IMPLICIT there or in a
    !> host, else the default rule.
    function implicit_tinfo(name, s) result(t)
        character(*), intent(in) :: name
        integer, value :: s
        type(tinfo_t) :: t
        integer :: sc, l
        l = iachar(name(1:1)) - iachar('a') + 1
        sc = s
        do while (sc > 0 .and. l >= 1 .and. l <= 26)
            if (imp_ty(l, sc) /= TT_NONE) then
                t%ty = imp_ty(l, sc)
                t%kind = imp_kind(l, sc)
                return
            end if
            sc = parent_of(sc)
        end do
        if (index('ijklmn', name(1:1)) > 0) then
            t%ty = TT_INT
        else
            t%ty = TT_REAL
        end if
        t%kind = 4
    end function implicit_tinfo

    !> A name used with no declaration where implicit typing applies: a
    !> variable of the unit, of its implicit type, declared in the output.
    integer function add_implicit(name, s, what) result(id)
        character(*), intent(in) :: name
        integer, value :: s, what
        integer :: u
        ! (Of the unit: not of a BLOCK inside it.)
        u = s
        do while (u > 0)
            if (scope_node(u) /= 0) exit
            u = parent_of(u)
        end do
        if (u == 0) u = s
        id = add_sym(name, u, what)
        syms(id)%t = implicit_tinfo(name, u)
        call record_implicit(id)
    end function add_implicit

    subroutine record_implicit(id)
        integer, value :: id
        integer, allocatable :: tmp(:)
        if (.not. allocated(implicit_decl)) allocate (implicit_decl(16))
        if (nimplicit == size(implicit_decl)) then
            allocate (tmp(2*nimplicit))
            tmp(1:nimplicit) = implicit_decl(1:nimplicit)
            call move_alloc(tmp, implicit_decl)
        end if
        nimplicit = nimplicit + 1
        implicit_decl(nimplicit) = id
    end subroutine record_implicit

    !> A reference to external function id from the current scope: recorded
    !> when implicit typing applies there (see ext_ref_scope).
    subroutine note_external_ref(id)
        integer, value :: id
        integer :: u, k
        if (.not. implicit_on(cur_scope)) return
        u = cur_scope
        do while (u > 0)
            if (scope_node(u) /= 0) exit
            u = parent_of(u)
        end do
        if (u == 0) u = cur_scope
        do k = 1, size(ext_ref_id)
            if (ext_ref_id(k) == id .and. ext_ref_scope(k) == u) return
        end do
        ext_ref_scope = [ext_ref_scope, u]
        ext_ref_id = [ext_ref_id, id]
    end subroutine note_external_ref

    !> Whether the backend gives unit u IMPLICIT NONE: a program, external
    !> procedure or module in which implicit typing applied.
    logical function implicit_none_for(u) result(yes)
        integer, value :: u
        integer :: s
        yes = .false.
        if (u > size(uscope)) return
        s = uscope(u)
        if (s == 0) return
        if (parent_of(s) /= 1) return
        yes = implicit_on(s)
    end function implicit_none_for

    !> Whether unit u (a program, external procedure or module) has no
    !> IMPLICIT statement and sfort gave it no implicit typing (free form,
    !> without --implicit-typing): IMPLICIT NONE in effect, but not stated.
    logical function implicit_none_unstated(u) result(yes)
        integer, value :: u
        integer :: s, k
        yes = .false.
        if (u <= 0 .or. u > size(uscope)) return
        s = uscope(u)
        if (s == 0) return
        if (parent_of(s) /= 1) return
        if (imp_state(s) /= 1) return
        yes = .not. any([(nodes(kid(u, k))%kind == N_IMPLICIT_NONE, k=1, nkids(u))])
    end function implicit_none_unstated

    !> The declarations of the names unit u typed implicitly (kinds as
    !> decl_type_text spells them, the ISO_FORTRAN_ENV names they need added
    !> to need, as |name|).
    subroutine implicit_declarations(u, lines, need)
        integer, value :: u
        type(why_t), allocatable, intent(out) :: lines(:)
        character(:), allocatable, intent(inout) :: need
        type(tinfo_t) :: t
        character(:), allocatable :: iso, spec
        integer :: k, s, j
        logical :: found
        allocate (lines(0))
        if (u > size(uscope)) return
        s = uscope(u)
        if (s == 0) return
        ! (The names of a type in one declaration, in the order typed.)
        do k = 1, nimplicit
            if (syms(implicit_decl(k))%scope /= s) cycle
            t = syms(implicit_decl(k))%t
            t%rank = 0
            spec = decl_type_text(t, u, iso)//' :: '
            if (len(iso) > 0 .and. index(need, '|'//iso//'|') == 0) need = need//iso//'|'
            found = .false.
            do j = 1, size(lines)
                if (len(lines(j)%s) < len(spec)) cycle
                if (lines(j)%s(1:len(spec)) /= spec) cycle
                lines(j)%s = lines(j)%s//', '//syms(implicit_decl(k))%name
                found = .true.
                exit
            end do
            if (.not. found) lines = [lines, why_t(spec//syms(implicit_decl(k))%name)]
        end do
        do k = 1, size(ext_ref_id)
            if (ext_ref_scope(k) /= s) cycle
            t = syms(ext_ref_id(k))%t
            t%rank = 0
            lines = [lines, why_t(decl_type_text(t, u, iso)//', external :: '//syms(ext_ref_id(k))%name)]
            if (len(iso) > 0 .and. index(need, '|'//iso//'|') == 0) need = need//iso//'|'
        end do
    end subroutine implicit_declarations

    !> The scope of a unit (program, module or procedure), by its node.
    subroutine proc_scope_set(u, s)
        integer, value :: u, s
        uscope(u) = s
        scope_node(s) = u
        ! (A program, external procedure or module: implicit typing as the
        ! compiler gives it, by the option or a file in fixed form.)
        if (parent_of(s) == 1) imp_state(s) = merge(2, 1, typing_implicit .or. fixed_line(nodes(u)%line))
    end subroutine proc_scope_set

    integer function proc_scope(u)
        integer, value :: u
        proc_scope = uscope(u)
    end function proc_scope

    !> Whether name, in unit u, is an external procedure of the file (one
    !> the backend may put in a module): not a variable, dummy, statement
    !> function, internal or module procedure of u or its host with that
    !> name, nor the intrinsic it may also name.
    logical function names_procedure(u, name) result(yes)
        integer, value :: u
        character(*), intent(in) :: name
        yes = .false.
        if (u <= 0 .or. u > size(uscope)) return
        if (uscope(u) == 0) return
        yes = file_proc(name, uscope(u), .true.) > 0
    end function names_procedure

    !> Whether name, in unit u, is a procedure without an interface of its
    !> own there: a dummy procedure, an external procedure of the file, or
    !> one outside it; not an internal or module procedure, one an interface
    !> body declares, a statement function or a generic. (IMPLICIT NONE
    !> (EXTERNAL) requires EXTERNAL for those the backend gives no
    !> interface.)
    logical function implicit_proc(u, name) result(yes)
        integer, value :: u
        character(*), intent(in) :: name
        integer :: id
        yes = .false.
        if (u <= 0 .or. u > size(uscope)) return
        if (uscope(u) == 0) return
        id = lookup(name, uscope(u))
        if (id == 0) return
        if (syms(id)%what /= W_FUNC .and. syms(id)%what /= W_SUB .and. syms(id)%what /= W_EXT) return
        if (syms(id)%stmt_fn) return
        if (syms(id)%scope /= 1 .and. syms(id)%pnode > 0) return
        ! (Not one a module or host declares: EXTERNAL there, or an
        ! interface in a module copied as written.)
        if (syms(id)%scope /= 1 .and. syms(id)%scope /= uscope(u)) return
        if (module_names(uscope(u), name)) return
        yes = .true.
    end function implicit_proc

    !> Whether a module that scope s or a host of it USEs names name in its
    !> specification part (and the USE does not leave it out by ONLY), under
    !> its own name or one the USE renames to name.
    logical function module_names(s, name) result(yes)
        integer, value :: s
        character(*), intent(in) :: name
        integer :: sc, u, k, us, m
        character(:), allocatable :: mname
        yes = .false.
        sc = s
        do while (sc > 1)
            u = scope_node(sc)
            if (u > 0) then
                do k = 1, nkids(u)
                    us = kid(u, k)
                    if (nodes(us)%kind /= N_USE) cycle
                    if (nodes(us)%op == 1) cycle
                    if (nodes(us)%ival == 1) then
                        if (.not. any([(nodes(kid(us, m))%name == name, m=1, nkids(us))])) cycle
                    end if
                    ! (Its name in the module, where the USE renames it: w => v.)
                    mname = name
                    do m = 1, nkids(us)
                        if (nodes(kid(us, m))%name == name .and. nodes(kid(us, m))%a > 0) &
                            mname = nodes(nodes(kid(us, m))%a)%name
                    end do
                    m = find_in(nodes(us)%name, 1)
                    if (m == 0) cycle
                    if (syms(m)%what /= W_MODULE .or. syms(m)%inner <= 0) cycle
                    if (scope_node(syms(m)%inner) <= 0) cycle
                    if (spec_mentions(scope_node(syms(m)%inner), mname)) then
                        yes = .true.
                        return
                    end if
                end do
            end if
            sc = parent_of(sc)
        end do
    end function module_names

    !> Whether name appears in the specification part of module m.
    logical function spec_mentions(m, name) result(yes)
        integer, value :: m
        character(*), intent(in) :: name
        integer :: k
        yes = .false.
        do k = 1, nkids(m)
            if (nodes(kid(m, k))%kind == N_FUNCTION) cycle
            call look(kid(m, k))
            if (yes) return
        end do
    contains
        recursive subroutine look(n)
            integer, value :: n
            integer :: j
            if (n <= 0 .or. yes) return
            if (allocated(nodes(n)%name)) then
                if (nodes(n)%name == name) then
                    yes = .true.
                    return
                end if
            end if
            do j = 1, nkids(n)
                call look(kid(n, j))
            end do
        end subroutine look
    end function spec_mentions

    !> Whether name, in procedure u, is a variable of u's own: not a dummy,
    !> named constant, or anything of a module or host.
    logical function local_variable(u, name) result(yes)
        integer, value :: u
        character(*), intent(in) :: name
        integer :: id, k, args
        yes = .false.
        if (u <= 0 .or. u > size(uscope)) return
        if (uscope(u) == 0) return
        id = lookup(name, uscope(u))
        if (id == 0) return
        if (syms(id)%what /= W_VAR .or. syms(id)%scope /= uscope(u)) return
        args = nodes(u)%a
        if (args > 0) then
            do k = 1, nkids(args)
                if (nodes(kid(args, k))%name == name) return
            end do
        end if
        yes = .true.
    end function local_variable

    !> The external procedure of the file (its node) that name refers to in
    !> unit u (an intrinsic of that name being the intrinsic), or 0.
    integer function file_procedure(u, name) result(p)
        integer, value :: u
        character(*), intent(in) :: name
        p = 0
        if (u <= 0 .or. u > size(uscope)) return
        if (uscope(u) == 0) return
        p = file_proc(name, uscope(u), .true.)
    end function file_procedure

    !> Whether name, in unit u, is a variable from outside it: of a module it
    !> uses (or its host uses), or of its host.
    logical function outer_variable(u, name) result(yes)
        integer, value :: u
        character(*), intent(in) :: name
        integer :: id
        yes = .false.
        if (u <= 0 .or. u > size(uscope)) return
        if (uscope(u) == 0) return
        id = lookup(name, uscope(u))
        if (id == 0) return
        yes = syms(id)%what == W_VAR .and. (syms(id)%scope /= uscope(u) .or. syms(id)%used)
    end function outer_variable

    !> Whether reference e, name(...), of a CHARACTER scalar cannot be a
    !> substring: it has arguments, none a range (lo:hi). It is then a
    !> function reference, as CHARACTER(2) STATE_ID declares a function.
    logical function not_substring(e) result(yes)
        integer, value :: e
        integer :: j
        yes = nkids(e) > 0
        do j = 1, nkids(e)
            if (nodes(kid(e, j))%kind == N_RANGE) yes = .false.
        end do
    end function not_substring

    !> Whether dummy name of procedure u is a procedure (called, or declared
    !> EXTERNAL).
    logical function dummy_procedure(u, name) result(yes)
        integer, value :: u
        character(*), intent(in) :: name
        integer :: id
        yes = .false.
        if (u <= 0 .or. u > size(uscope)) return
        if (uscope(u) == 0) return
        id = find_in(name, uscope(u))
        if (id == 0) return
        yes = syms(id)%what == W_FUNC .or. syms(id)%what == W_SUB .or. syms(id)%what == W_EXT
    end function dummy_procedure

    !> The external procedure of the file (its node) that name refers to in
    !> scope sc, or 0. as_intrinsic: a function of the file that is also an
    !> intrinsic function up to F2018, not declared in sc, is the intrinsic
    !> (as type_call has it).
    integer function file_proc(name, sc, as_intrinsic) result(p)
        character(*), intent(in) :: name
        integer, value :: sc
        logical, intent(in) :: as_intrinsic
        integer :: id, g, k, args, r, ss
        p = 0
        id = lookup(name, sc)
        if (id == 0) return
        if (syms(id)%what /= W_FUNC .and. syms(id)%what /= W_SUB .and. syms(id)%what /= W_EXT) return
        if (syms(id)%stmt_fn) return
        ss = syms(id)%scope
        if (ss /= 1) then
            ! (A procedure with a body here, internal or of a module, is not
            ! the file's; nor is a dummy procedure.)
            if (syms(id)%pnode > 0) return
            if (scope_node(ss) > 0) then
                if (nodes(scope_node(ss))%kind == N_FUNCTION) then
                    args = nodes(scope_node(ss))%a
                    if (args > 0) then
                        do k = 1, nkids(args)
                            if (nodes(kid(args, k))%name == name) return
                        end do
                    end if
                end if
            end if
        else if (as_intrinsic .and. syms(id)%what == W_FUNC) then
            if (index(STANDARD_FUNCTIONS, ' '//name//' ') > 0) then
                r = intrinsic_year(name)
                if (r >= 0 .and. r <= 2018 .and. (std_level == 0 .or. r <= std_level)) return
            end if
        end if
        g = find_in(name, 1)
        if (g == 0) return
        if (syms(g)%pnode <= 0) return
        if (nodes(syms(g)%pnode)%kind /= N_FUNCTION) return
        p = syms(g)%pnode
    end function file_proc

    !> A call (N_CALL, N_CALL_STMT) in the current scope, for check_file_calls.
    subroutine note_call(e)
        integer, value :: e
        integer, allocatable :: t1(:), t2(:)
        type(why_t), allocatable :: t3(:)
        logical, allocatable :: t4(:)
        integer :: j, a
        if (npcall == size(pcall_node)) then
            allocate (t1(2*npcall), t2(2*npcall), t3(2*npcall), t4(2*npcall))
            t1(1:npcall) = pcall_node(1:npcall)
            t2(1:npcall) = pcall_scope(1:npcall)
            t3(1:npcall) = pcall_busy(1:npcall)
            t4(1:npcall) = pcall_copyok(1:npcall)
            call move_alloc(t1, pcall_node)
            call move_alloc(t2, pcall_scope)
            call move_alloc(t3, pcall_busy)
            call move_alloc(t4, pcall_copyok)
        end if
        npcall = npcall + 1
        pcall_node(npcall) = e
        pcall_scope(npcall) = cur_scope
        pcall_copyok(npcall) = nodes(e)%kind == N_CALL_STMT .or. (hoist_ok .and. implied_depth == 0)
        pcall_busy(npcall)%s = '|'
        if (len(active_do) > 1) then
            do j = 1, nkids(e)
                a = kid(e, j)
                if (nodes(a)%kind /= N_NAME) cycle
                if (index(active_do, '|'//nodes(a)%name//'|') > 0) &
                    pcall_busy(npcall)%s = pcall_busy(npcall)%s//int_str(int(j, kind=i8))//'|'
            end do
        end if
    end subroutine note_call

    !> Whether argument j of call e (N_CALL, N_CALL_STMT) is a DO variable
    !> active there, which the procedure called must not change.
    logical function arg_busy(e, j) result(yes)
        integer, value :: e, j
        integer :: i
        yes = .false.
        do i = npcall, 1, -1
            if (pcall_node(i) /= e) cycle
            yes = index(pcall_busy(i)%s, '|'//int_str(int(j, kind=i8))//'|') > 0
            return
        end do
    end function arg_busy

    !> Why the backend cannot put external procedure p in a module ('' if it
    !> can): a call of it that is valid only without an explicit interface.
    function external_why(p) result(why)
        integer, value :: p
        character(:), allocatable :: why
        why = ''
        if (.not. allocated(ext_why)) return
        if (p <= 0 .or. p > size(ext_why)) return
        if (allocated(ext_why(p)%s)) why = ext_why(p)%s
    end function external_why

    !> The calls of external procedures of the file that gfortran accepts
    !> only without an explicit interface (as FORTRAN 77 code makes them),
    !> by procedure (ext_why): the backend leaves those procedures external,
    !> since in a module every call of them is checked against their
    !> dummies, and a different number of arguments, an argument of another
    !> type or kind, a scalar for an array (other than an array element or a
    !> CHARACTER scalar, which sequence association allows), an array for a
    !> scalar, or a procedure for a variable or the reverse, is an error.
    subroutine check_file_calls()
        integer :: i, e, p, bad, d, x, j
        character(:), allocatable :: why
        allocate (ext_why(size(nodes)), fixed_args(size(nodes)), call_fixed(size(nodes)), nocopy_args(size(nodes)))
        if (allocated(pe_p)) deallocate (pe_p, pe_j, pe_kind, pe_q, pe_qj, pe_e)
        allocate (pe_p(64), pe_j(64), pe_kind(64), pe_q(64), pe_qj(64), pe_e(64))
        npe = 0
        do i = 1, npcall
            e = pcall_node(i)
            if (nodes(e)%kind == N_CALL) then
                if (ann(e)%callee /= CALLEE_PROC) cycle
            end if
            p = file_proc(nodes(e)%name, pcall_scope(i), .false.)
            if (p == 0) cycle
            call note_proc_args(e, p, pcall_scope(i))
            ! (The actual arguments that cannot be changed.)
            if (.not. allocated(fixed_args(p)%s)) fixed_args(p)%s = '|'
            do j = 1, nkids(e)
                if (definable(kid(e, j), pcall_scope(i)) .and. &
                    index(pcall_busy(i)%s, '|'//int_str(int(j, kind=i8))//'|') == 0) cycle
                if (index(fixed_args(p)%s, '|'//int_str(int(j, kind=i8))//'|') == 0) &
                    fixed_args(p)%s = fixed_args(p)%s//int_str(int(j, kind=i8))//'|'
                if (pcall_copyok(i)) then
                    if (.not. allocated(call_fixed(e)%s)) call_fixed(e)%s = '|'
                    call_fixed(e)%s = call_fixed(e)%s//int_str(int(j, kind=i8))//'|'
                else
                    if (.not. allocated(nocopy_args(p)%s)) nocopy_args(p)%s = '|'
                    if (index(nocopy_args(p)%s, '|'//int_str(int(j, kind=i8))//'|') == 0) &
                        nocopy_args(p)%s = nocopy_args(p)%s//int_str(int(j, kind=i8))//'|'
                end if
            end do
            if (allocated(ext_why(p)%s)) cycle
            why = call_mismatch(e, p, pcall_scope(i), bad)
            if (len(why) == 0) cycle
            ext_why(p)%s = why//' (line '//int_str(int(local_line(nodes(e)%line), kind=i8))//')'
            ! (A procedure passed for a variable that is the caller's own
            ! EXTERNAL dummy of unknown kind: gfortran then takes that dummy
            ! for a subroutine, and rejects a function passed to the caller.)
            if (bad == 0) cycle
            if (nodes(bad)%kind /= N_NAME) cycle
            d = lookup(nodes(bad)%name, pcall_scope(i))
            if (d == 0) cycle
            if (syms(d)%what /= W_EXT) cycle
            x = scope_node(syms(d)%scope)
            if (x <= 0 .or. x > size(ext_why)) cycle
            if (allocated(ext_why(x)%s)) cycle
            ext_why(x)%s = 'passes its dummy procedure '//nodes(bad)%name//' on for a variable (line '// &
                           int_str(int(local_line(nodes(e)%line), kind=i8))//')'
        end do
    end subroutine check_file_calls

    !> For call e (in scope sc) of external procedure p: what it passes for
    !> each dummy procedure of p (pe_p ...).
    subroutine note_proc_args(e, p, sc)
        integer, value :: e, p, sc
        integer :: args, j, a, kind, q, qj, id, c, k
        args = nodes(p)%a
        if (args <= 0) return
        do j = 1, min(nkids(e), nkids(args))
            if (.not. dummy_procedure(p, nodes(kid(args, j))%name)) cycle
            a = kid(e, j)
            kind = 3
            q = 0
            qj = 0
            if (nodes(a)%kind == N_NAME) then
                q = file_proc(nodes(a)%name, sc, .false.)
                if (q > 0) then
                    kind = 1
                else
                    id = lookup(nodes(a)%name, sc)
                    if (id > 0) then
                        c = scope_node(syms(id)%scope)
                        if (c > 0) then
                            if (nodes(c)%kind == N_FUNCTION .and. nodes(c)%a > 0) then
                                do k = 1, nkids(nodes(c)%a)
                                    if (nodes(kid(nodes(c)%a, k))%name == nodes(a)%name) then
                                        kind = 2
                                        q = c
                                        qj = k
                                    end if
                                end do
                            end if
                        end if
                    end if
                end if
            end if
            if (npe == size(pe_p)) then
                pe_p = [pe_p, pe_p]
                pe_j = [pe_j, pe_j]
                pe_kind = [pe_kind, pe_kind]
                pe_q = [pe_q, pe_q]
                pe_qj = [pe_qj, pe_qj]
                pe_e = [pe_e, pe_e]
            end if
            npe = npe + 1
            pe_p(npe) = p
            pe_j(npe) = j
            pe_kind(npe) = kind
            pe_q(npe) = q
            pe_qj(npe) = qj
            pe_e(npe) = e
        end do
    end subroutine note_proc_args

    !> The type of name in procedure f's own scope (a dummy, or the result
    !> variable), or of f itself as a function of the file; TT_NONE if not
    !> known.
    function name_tinfo(f, name) result(t)
        integer, value :: f
        character(*), intent(in) :: name
        type(tinfo_t) :: t
        integer :: id
        t = tinfo_t()
        if (f <= 0 .or. f > size(uscope)) return
        if (uscope(f) == 0) return
        id = find_in(name, uscope(f))
        if (id == 0 .and. name == nodes(f)%name) id = find_in(name, 1)
        if (id == 0) return
        t = syms(id)%t
    end function name_tinfo

    !> p if it is a procedure's node with its dummies (an N_FUNCTION with an
    !> argument list; not a separate module procedure, MODULE PROCEDURE p,
    !> whose dummies are its interface body's), else 0.
    integer function interface_node(p) result(f)
        integer, value :: p
        f = 0
        if (p <= 0 .or. p > size(nodes)) return
        if (nodes(p)%kind /= N_FUNCTION) return
        if (iand(nodes(p)%ival, int(FN_MODPROC, kind=i8)) /= 0) return
        f = p
    end function interface_node

    !> For each actual argument of call e (an N_CALL or N_CALL_STMT whose
    !> procedure has an explicit interface, ann(e)%proc): the keyword of the
    !> dummy it is given to by position, from the first OPTIONAL one on
    !> (after a keyword all arguments need one); '' for one with a keyword
    !> already, one before, and all where the procedure is not known.
    !> optional_at is the first argument given to an OPTIONAL dummy by
    !> position, or 0.
    subroutine optional_keywords(e, kws, optional_at)
        integer, value :: e
        type(why_t), allocatable, intent(out) :: kws(:)
        integer, intent(out) :: optional_at
        integer :: f, j, nd
        character(:), allocatable :: dn
        allocate (kws(nkids(e)))
        do j = 1, nkids(e)
            kws(j)%s = ''
        end do
        optional_at = 0
        if (e <= 0 .or. e > size(ann)) return
        f = ann(e)%proc
        if (f <= 0) return
        nd = 0
        if (nodes(f)%a > 0) nd = nkids(nodes(f)%a)
        do j = 1, nkids(e)
            if (nodes(kid(e, j))%kind == N_KWARG) exit
            if (j > nd) return
            dn = nodes(kid(nodes(f)%a, j))%name
            if (dn == '*' .or. len(dn) == 0) return
            if (optional_at == 0 .and. dummy_optional(f, dn)) optional_at = j
            if (optional_at > 0) kws(j)%s = dn
        end do
    contains
        logical function dummy_optional(f, dn) result(yes)
            integer, value :: f
            character(*), intent(in) :: dn
            integer :: q, d, x
            yes = .false.
            do q = 1, nkids(f)
                d = kid(f, q)
                if (nodes(d)%kind /= N_DECL) cycle
                if (iand(nodes(d)%ival, int(DECL_OPTIONAL, kind=i8)) == 0) cycle
                do x = 1, nkids(d)
                    if (nodes(kid(d, x))%name == dn) yes = .true.
                end do
            end do
        end function dummy_optional
    end subroutine optional_keywords

    !> Whether explicit-shape dummy dn of external procedure p may be
    !> declared assumed shape, x(:) for x(n), x(0:) for x(0:n), and mean
    !> the same (the Fortran backend's --assumed-shape, -Wcould-be-assumed-
    !> shape): a file with a main program, whose calls are all seen, p not
    !> a library's nor passed as an argument; dn of rank 1, not ALLOCATABLE,
    !> POINTER or VALUE, nor assumed size; every call passing an array of
    !> rank 1 (not an array element, which passes the elements from it on,
    !> nor an assumed-size array); and p using only elements of dn and
    !> sections with both bounds (not dn whole, nor its bounds or size,
    !> which would become those of the actual argument), none passed to a
    !> procedure that is not intrinsic.
    logical function assumable_dummy(p, dn) result(yes)
        integer, value :: p
        character(*), intent(in) :: dn
        integer :: i, j, e, a, args, pos, sh, r, id, c
        integer(i8) :: bits
        logical :: main
        yes = .false.
        if (p <= 0 .or. file_root <= 0) return
        if (nodes(p)%kind /= N_FUNCTION) return
        if (scan(nodes(p)%name, ' $') > 0) return
        if (allocated(lib_part)) then
            if (p <= size(lib_part)) then
                if (lib_part(p)) return
            end if
        end if
        main = .false.
        j = 0
        do i = 1, nkids(file_root)
            if (nodes(kid(file_root, i))%kind == N_PROGRAM) main = .true.
            if (kid(file_root, i) == p) j = i
        end do
        if (.not. main .or. j == 0) return
        args = nodes(p)%a
        if (args <= 0) return
        pos = 0
        do i = 1, nkids(args)
            if (nodes(kid(args, i))%name == dn) pos = i
        end do
        if (pos == 0) return
        call shape_of(p, dn, sh, bits)
        if (sh <= 0) return
        if (iand(bits, int(DECL_ALLOCATABLE + DECL_POINTER + DECL_VALUE, kind=i8)) /= 0) return
        if (nkids(sh) /= 1) return
        r = kid(sh, 1)
        if (nodes(r)%kind == N_RANGE) then
            if (nodes(r)%ival == 1 .or. nodes(r)%b == 0) return
        end if
        ! (p passed as an argument, or the target of a procedure pointer,
        ! where calls of it are not seen.)
        do i = 1, size(nodes)
            select case (nodes(i)%kind)
            case (N_CALL, N_CALL_STMT)
                do j = 1, nkids(i)
                    a = kid(i, j)
                    if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
                    if (a <= 0) cycle
                    if (nodes(a)%kind /= N_NAME) cycle
                    if (nodes(a)%name == nodes(p)%name) return
                end do
            case (N_PTR_ASSIGN)
                a = nodes(i)%b
                if (a <= 0) cycle
                if (nodes(a)%kind /= N_NAME) cycle
                if (nodes(a)%name == nodes(p)%name) return
            end select
        end do
        ! (Its calls.)
        do i = 1, npcall
            e = pcall_node(i)
            if (file_proc(nodes(e)%name, pcall_scope(i), .false.) /= p) cycle
            a = 0
            do j = 1, nkids(e)
                if (nodes(kid(e, j))%kind == N_KWARG) then
                    if (nodes(kid(e, j))%name == dn) a = nodes(kid(e, j))%a
                else if (j == pos) then
                    a = kid(e, j)
                end if
            end do
            if (a <= 0) cycle
            if (a > size(ann)) return
            if (ann(a)%rank /= 1) return
            if (nodes(a)%kind == N_NAME) then
                ! (Not an assumed-size array of the caller.)
                id = lookup(nodes(a)%name, pcall_scope(i))
                if (id <= 0) return
                c = scope_node(syms(id)%scope)
                if (c <= 0) return
                call shape_of(c, nodes(a)%name, sh, bits)
                if (sh <= 0) return
                r = kid(sh, nkids(sh))
                if (nodes(r)%kind == N_RANGE) then
                    if (nodes(r)%ival == 1) return
                end if
            end if
        end do
        ! (Its uses in p.)
        do i = 1, nkids(p)
            if (nodes(kid(p, i))%kind == N_DECL) cycle
            if (.not. uses_ok(kid(p, i), .false.)) return
        end do
        yes = .true.
    contains
        !> The shape of name declared in unit u (its entity's or its
        !> declaration's), and the declaration's attributes.
        subroutine shape_of(u, name, s, b)
            integer, intent(in) :: u
            character(*), intent(in) :: name
            integer, intent(out) :: s
            integer(i8), intent(out) :: b
            integer :: q, k, d
            s = 0
            b = 0
            do q = 1, nkids(u)
                d = kid(u, q)
                if (nodes(d)%kind /= N_DECL) cycle
                do k = 1, nkids(d)
                    if (nodes(kid(d, k))%name /= name) cycle
                    b = ior(b, nodes(d)%ival)
                    if (nodes(kid(d, k))%b /= 0) then
                        s = nodes(kid(d, k))%b
                    else if (nodes(d)%b /= 0) then
                        s = nodes(d)%b
                    end if
                end do
            end do
        end subroutine shape_of

        !> Whether node x uses dn only as elements and bounded sections;
        !> passed, whether x is an actual argument of a procedure that is
        !> not intrinsic.
        recursive logical function uses_ok(x, passed) result(ok)
            integer, intent(in) :: x
            logical, intent(in) :: passed
            integer :: q, y
            logical :: args_passed
            ok = .true.
            if (x <= 0) return
            select case (nodes(x)%kind)
            case (N_NAME)
                ok = nodes(x)%name /= dn
                return
            case (N_DECL)
                return
            end select
            if (nodes(x)%kind == N_CALL .and. nodes(x)%name == dn) then
                if (passed) then
                    ok = .false.
                    return
                end if
                do q = 1, nkids(x)
                    y = kid(x, q)
                    if (nodes(y)%kind == N_RANGE) then
                        if (nodes(y)%a == 0 .or. nodes(y)%b == 0) then
                            ok = .false.
                            return
                        end if
                    end if
                    if (.not. uses_ok(y, .false.)) then
                        ok = .false.
                        return
                    end if
                end do
                return
            end if
            args_passed = .false.
            if (nodes(x)%kind == N_CALL_STMT) then
                args_passed = .true.
            else if (nodes(x)%kind == N_CALL .and. x <= size(ann)) then
                args_passed = ann(x)%callee == CALLEE_PROC
            end if
            if (nodes(x)%kind == N_KWARG) args_passed = passed
            ok = uses_ok(nodes(x)%a, nodes(x)%kind == N_KWARG .and. passed) .and. uses_ok(nodes(x)%b, .false.) &
                 .and. uses_ok(nodes(x)%c, .false.) .and. uses_ok(nodes(x)%d, .false.)
            if (.not. ok) return
            do q = 1, nkids(x)
                if (.not. uses_ok(kid(x, q), args_passed)) then
                    ok = .false.
                    return
                end if
            end do
        end function uses_ok
    end function assumable_dummy

    !> Whether dummy dn of procedure f keeps its value throughout: declared
    !> INTENT(IN) (not VALUE, which the procedure may change), or without
    !> an INTENT and nothing changing it (dummy_in).
    logical function dummy_fixed(f, dn) result(yes)
        integer, value :: f
        character(*), intent(in) :: dn
        integer :: q, e, d
        yes = .false.
        do q = 1, nkids(f)
            d = kid(f, q)
            if (nodes(d)%kind /= N_DECL) cycle
            do e = 1, nkids(d)
                if (nodes(kid(d, e))%name /= dn) cycle
                if (iand(nodes(d)%ival, int(DECL_VALUE, kind=i8)) /= 0) return
                if (iand(nodes(d)%ival, int(DECL_INTENT_IN, kind=i8)) /= 0) yes = .true.
            end do
        end do
        if (.not. yes) yes = dummy_in(f, dn)
    end function dummy_fixed

    !> The INTENT declared for dummy dn of procedure f: 1 IN (or VALUE),
    !> 2 OUT, 3 INOUT, 0 none.
    integer function dummy_intent_declared(f, dn) result(k)
        integer, value :: f
        character(*), intent(in) :: dn
        integer :: q, e, d
        integer(i8) :: b
        k = 0
        do q = 1, nkids(f)
            d = kid(f, q)
            if (nodes(d)%kind /= N_DECL) cycle
            do e = 1, nkids(d)
                if (nodes(kid(d, e))%name /= dn) cycle
                b = nodes(d)%ival
                if (iand(b, int(DECL_INTENT_IN + DECL_VALUE, kind=i8)) /= 0) k = 1
                if (iand(b, int(DECL_INTENT_OUT, kind=i8)) /= 0) k = 2
                if (iand(b, int(DECL_INTENT_INOUT, kind=i8)) /= 0) k = 3
            end do
        end do
    end function dummy_intent_declared

    !> Whether actual argument a, of a call in unit u, may be changed
    !> (definable).
    logical function arg_definable(u, a) result(yes)
        integer, value :: u, a
        yes = .true.
        if (u <= 0 .or. u > size(uscope)) return
        if (uscope(u) == 0) return
        yes = definable(a, uscope(u))
    end function arg_definable

    !> Whether actual argument a (in scope sc) is a variable that may be
    !> changed: a variable (not a named constant, nor a dummy declared
    !> INTENT(IN)), an element, section, substring or component of one.
    recursive logical function definable(a, sc) result(yes)
        integer, value :: a, sc
        integer :: id, u, q, e
        yes = .false.
        select case (nodes(a)%kind)
        case (N_NAME)
            id = lookup(nodes(a)%name, sc)
            if (id == 0) return
            if (syms(id)%what /= W_VAR) return
            u = scope_node(syms(id)%scope)
            if (u > 0) then
                if (nodes(u)%kind == N_FUNCTION .or. nodes(u)%kind == N_PROGRAM) then
                    do q = 1, nkids(u)
                        if (nodes(kid(u, q))%kind /= N_DECL) cycle
                        if (iand(nodes(kid(u, q))%ival, int(DECL_INTENT_IN, kind=i8)) == 0) cycle
                        do e = 1, nkids(kid(u, q))
                            if (nodes(kid(kid(u, q), e))%name == nodes(a)%name) return
                        end do
                    end do
                end if
            end if
            yes = .true.
        case (N_CALL)
            if (a > size(ann)) return
            if (ann(a)%callee /= CALLEE_NONE) return
            id = lookup(nodes(a)%name, sc)
            if (id == 0) return
            yes = syms(id)%what == W_VAR
        case (N_SUBSTR, N_COMPONENT)
            yes = definable(nodes(a)%a, sc)
        end select
    end function definable

    !> Whether dummy dn of procedure f is a scalar of numeric or LOGICAL
    !> type, to which a call that passes a value that cannot be changed (a
    !> constant, an expression, an active DO variable) can pass a copy in a
    !> temporary (the backend's sfort_copy<k>), so that its calls do not
    !> stop it being INTENT(INOUT): a CALL statement, and a function
    !> reference where its statement allows (pcall_copyok).
    logical function copyable_dummy(f, dn) result(yes)
        integer, value :: f
        character(*), intent(in) :: dn
        integer :: id
        yes = .false.
        if (f <= 0 .or. f > size(uscope)) return
        if (nodes(f)%kind /= N_FUNCTION .or. uscope(f) == 0) return
        id = find_in(dn, uscope(f))
        if (id == 0) return
        if (syms(id)%what /= W_VAR .or. syms(id)%t%rank /= 0) return
        select case (syms(id)%t%ty)
        case (TT_INT, TT_REAL, TT_COMPLEX, TT_LOGICAL)
            yes = .true.
        end select
    end function copyable_dummy

    !> The units of library files (by node), whose INTENTs must be those of
    !> the library written alone: a procedure of the program they call is
    !> unknown to them (callee_keeps). The results found so far are
    !> dropped.
    subroutine set_library_units(mask)
        logical, intent(in) :: mask(:)
        lib_part = mask
        if (allocated(din_proc)) deallocate (din_proc, din_state, din_name)
        allocate (din_proc(0), din_state(0), din_name(0))
    end subroutine set_library_units

    !> Whether actual argument j (by position among the arguments written)
    !> of call e (a CALL statement, or a function reference where a copy
    !> can be made) cannot be changed: a constant, an expression, an active
    !> DO variable.
    logical function arg_fixed(e, j) result(yes)
        integer, value :: e, j
        yes = .false.
        if (.not. allocated(call_fixed)) return
        if (e <= 0 .or. e > size(call_fixed)) return
        if (.not. allocated(call_fixed(e)%s)) return
        yes = index(call_fixed(e)%s, '|'//int_str(int(j, kind=i8))//'|') > 0
    end function arg_fixed

    !> Whether dummy dn of procedure f (not given an INTENT, nor found to
    !> have one) can be declared INTENT(INOUT): a data object of the kinds
    !> dummy_in takes, to which no call in the file passes a value that
    !> cannot be changed (by position), unless it is a copyable_dummy.
    logical function dummy_maybe_inout(f, dn) result(yes)
        integer, value :: f
        character(*), intent(in) :: dn
        integer :: q, e, d, id, args, pos
        integer(i8), parameter :: bad = int(DECL_POINTER + DECL_TARGET + DECL_VALUE + DECL_EXTERNAL + &
                                            DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT, kind=i8)
        yes = .false.
        if (f <= 0 .or. f > size(uscope)) return
        if (nodes(f)%kind /= N_FUNCTION .or. uscope(f) == 0) return
        if (dn == '*') return
        ! (An external procedure, whose calls the file has: check_file_calls.)
        id = find_in(nodes(f)%name, 1)
        if (id == 0) return
        if (syms(id)%pnode /= f) return
        id = find_in(dn, uscope(f))
        if (id == 0) return
        if (syms(id)%what /= W_VAR) return
        do q = 1, nkids(f)
            d = kid(f, q)
            select case (nodes(d)%kind)
            case (N_DECL)
                do e = 1, nkids(d)
                    if (nodes(kid(d, e))%name /= dn) cycle
                    if (iand(nodes(d)%ival, bad) /= 0) return
                    if (nodes(d)%op == BASE_PROCEDURE) return
                end do
            case (N_NAMELIST, N_INTERFACE)
                if (mentions_name(d, dn)) return
            end select
        end do
        args = nodes(f)%a
        pos = 0
        if (args > 0) then
            do q = 1, nkids(args)
                if (nodes(kid(args, q))%name == dn) pos = q
            end do
        end if
        if (pos == 0) return
        yes = .true.
        ! (A call passing what cannot be changed passes a copy instead:
        ! arg_fixed; not a function reference where no copy can be made.)
        if (copyable_dummy(f, dn)) then
            if (.not. allocated(nocopy_args)) return
            if (f > size(nocopy_args)) return
            if (.not. allocated(nocopy_args(f)%s)) return
            if (index(nocopy_args(f)%s, '|'//int_str(int(pos, kind=i8))//'|') == 0) return
        end if
        if (.not. allocated(fixed_args)) return
        if (f > size(fixed_args)) return
        if (.not. allocated(fixed_args(f)%s)) return
        yes = index(fixed_args(f)%s, '|'//int_str(int(pos, kind=i8))//'|') == 0
    end function dummy_maybe_inout

    !> What in call e (in scope sc) of external procedure p does not match
    !> p's dummies, or ''.
    function call_mismatch(e, p, sc, bad) result(why)
        integer, value :: e, p, sc
        !> The actual argument passed as a procedure for a variable, if that
        !> is what does not match.
        integer, intent(out) :: bad
        character(:), allocatable :: why
        integer :: args, nd, j, a, ds, g, v
        type(tinfo_t) :: at, dt
        logical :: dproc
        why = ''
        bad = 0
        args = nodes(p)%a
        nd = 0
        if (args > 0) nd = nkids(args)
        if (nkids(e) /= nd) then
            why = 'called with '//int_str(int(nkids(e), kind=i8))//' arguments, not '//int_str(int(nd, kind=i8))
            return
        end if
        if (nodes(e)%kind == N_CALL .and. nodes(p)%op /= 1) then
            ! (A function: its result as typed where it is called.)
            g = find_in(nodes(p)%name, 1)
            if (g > 0) then
                dt = syms(g)%t
                at = ann(e)
                if (dt%ty /= TT_NONE .and. at%ty /= TT_NONE .and. (dt%ty /= at%ty .or. &
                    (dt%ty /= TT_CHAR .and. dt%kind /= at%kind))) then
                    why = 'its result typed differently where it is called'
                    return
                end if
            end if
        end if
        do j = 1, nd
            a = kid(e, j)
            if (nodes(a)%kind == N_KWARG) then
                why = 'called with a keyword argument'
                return
            end if
            if (nodes(kid(args, j))%name == '*') cycle
            ds = find_in(nodes(kid(args, j))%name, uscope(p))
            dproc = .false.
            if (ds > 0) dproc = syms(ds)%what == W_FUNC .or. syms(ds)%what == W_SUB .or. syms(ds)%what == W_EXT
            if (a > size(ann)) cycle
            at = ann(a)
            if (dproc .neqv. at%ty == TT_PROC) then
                why = 'passed '//trim(merge('a procedure', 'a variable ', at%ty == TT_PROC))//' for dummy '// &
                      nodes(kid(args, j))%name
                if (at%ty == TT_PROC) bad = a
                return
            end if
            if (dproc .or. ds == 0) cycle
            if (syms(ds)%what /= W_VAR) cycle
            dt = syms(ds)%t
            if (dt%ty /= TT_NONE .and. at%ty /= TT_NONE) then
                if (dt%ty /= at%ty .or. (dt%ty /= TT_CHAR .and. dt%kind /= at%kind)) then
                    why = 'passed an argument of another type for dummy '//nodes(kid(args, j))%name
                    return
                end if
                if (dt%ty == TT_DERIVED) then
                    if (allocated(dt%dt) .and. allocated(at%dt)) then
                        if (dt%dt /= at%dt) then
                            why = 'passed an argument of another type for dummy '//nodes(kid(args, j))%name
                            return
                        end if
                    end if
                end if
            end if
            if (dt%rank == 0 .and. at%rank > 0) then
                why = 'passed an array for scalar dummy '//nodes(kid(args, j))%name
                return
            end if
            if (dt%rank > 0 .and. at%rank == 0 .and. at%ty /= TT_CHAR) then
                ! (An array element starts a sequence of elements.)
                v = 0
                if (nodes(a)%kind == N_CALL .and. ann(a)%callee == CALLEE_NONE) v = lookup(nodes(a)%name, sc)
                if (v > 0) then
                    if (syms(v)%t%rank > 0) cycle
                end if
                why = 'passed a scalar for array dummy '//nodes(kid(args, j))%name
                return
            end if
        end do
    end function call_mismatch

    !> Whether dummy argument dn of procedure f (not given an INTENT, or with
    !> inout, given INTENT(INOUT)) can be declared INTENT(IN): a data object
    !> (not a procedure, POINTER, TARGET, VALUE or in a NAMELIST) that
    !> nothing in f's body may change (may_change).
    logical function dummy_in(f, dn, inout) result(yes)
        integer, value :: f
        character(*), intent(in) :: dn
        logical, intent(in), optional :: inout
        integer :: q, e, d, id
        integer(i8) :: bad
        bad = int(DECL_POINTER + DECL_TARGET + DECL_VALUE + DECL_EXTERNAL + DECL_INTENT_IN + DECL_INTENT_OUT, kind=i8)
        if (.not. present(inout)) then
            bad = ior(bad, int(DECL_INTENT_INOUT, kind=i8))
        else if (.not. inout) then
            bad = ior(bad, int(DECL_INTENT_INOUT, kind=i8))
        end if
        yes = .false.
        if (f <= 0 .or. f > size(uscope)) return
        if (nodes(f)%kind /= N_FUNCTION .or. uscope(f) == 0) return
        if (dn == '*') return
        id = find_in(dn, uscope(f))
        if (id == 0) return
        if (syms(id)%what /= W_VAR) return
        do q = 1, nkids(f)
            d = kid(f, q)
            select case (nodes(d)%kind)
            case (N_DECL)
                do e = 1, nkids(d)
                    if (nodes(kid(d, e))%name /= dn) cycle
                    if (iand(nodes(d)%ival, bad) /= 0) return
                    if (nodes(d)%op == BASE_PROCEDURE) return
                end do
            case (N_NAMELIST, N_INTERFACE)
                if (mentions_name(d, dn)) return
            end select
        end do
        yes = .not. may_change(f, dn)
    end function dummy_in

    !> Whether dummy argument dn of procedure f (not given an INTENT) can be
    !> declared INTENT(OUT): its value on entry is never used, as the
    !> procedure always gives it a whole new value first. A data object of
    !> intrinsic type (not ALLOCATABLE, POINTER, TARGET, OPTIONAL or VALUE,
    !> where INTENT(OUT) would do more), given a value whole (covers) by a
    !> statement of the body itself, every statement before which neither
    !> mentions it nor may leave the procedure or jump (no RETURN, GO TO or
    !> arithmetic IF in it); not used in the specification part (a bound, a
    !> statement function), and f without internal procedures, which may
    !> use it. With inout, dn may be declared INTENT(INOUT).
    logical function dummy_out(f, dn, inout) result(yes)
        integer, value :: f
        character(*), intent(in) :: dn
        logical, intent(in), optional :: inout
        integer :: q, e, d, id, st
        integer(i8) :: bad
        logical :: started
        bad = int(DECL_POINTER + DECL_TARGET + DECL_VALUE + DECL_EXTERNAL + DECL_ALLOCATABLE + DECL_OPTIONAL + &
                  DECL_INTENT_IN + DECL_INTENT_OUT + DECL_CLASS, kind=i8)
        if (.not. present(inout)) then
            bad = ior(bad, int(DECL_INTENT_INOUT, kind=i8))
        else if (.not. inout) then
            bad = ior(bad, int(DECL_INTENT_INOUT, kind=i8))
        end if
        yes = .false.
        if (f <= 0 .or. f > size(uscope)) return
        if (nodes(f)%kind /= N_FUNCTION .or. uscope(f) == 0) return
        if (dn == '*') return
        id = find_in(dn, uscope(f))
        if (id == 0) return
        if (syms(id)%what /= W_VAR) return
        select case (syms(id)%t%ty)
        case (TT_INT, TT_REAL, TT_COMPLEX, TT_LOGICAL, TT_CHAR)
        case default
            return
        end select
        ! (Internal procedures may use it, by host association.)
        do q = 1, nkids(f)
            if (nodes(kid(f, q))%kind == N_CONTAINS) return
        end do
        started = .false.
        do q = 1, nkids(f)
            st = kid(f, q)
            select case (nodes(st)%kind)
            case (N_DECL)
                if (started) return
                if (mentions_name(nodes(st)%a, dn) .or. mentions_name(nodes(st)%b, dn) .or. &
                    mentions_name(nodes(st)%c, dn)) return
                do e = 1, nkids(st)
                    d = kid(st, e)
                    if (mentions_name(nodes(d)%a, dn) .or. mentions_name(nodes(d)%b, dn) .or. &
                        mentions_name(nodes(d)%c, dn) .or. mentions_name(nodes(d)%d, dn)) return
                    if (nodes(d)%name /= dn) cycle
                    if (iand(nodes(st)%ival, bad) /= 0) return
                    select case (nodes(st)%op)
                    case (BASE_DERIVED, BASE_PROCEDURE, BASE_TYPEOF)
                        return
                    end select
                end do
            case (N_USE, N_IMPLICIT_NONE, N_TYPEDEF, N_ACCESS, N_ATTR, N_DATA, N_INTERFACE, N_ENUM_TYPE, &
                  N_EQUIV, N_COMMON, N_NAMELIST)
                if (started) return
                if (mentions_name(st, dn)) return
            case default
                if (.not. started .and. nodes(st)%kind == N_ASSIGN) then
                    ! (A statement function's definition.)
                    if (nodes(st)%a > 0 .and. nodes(st)%a <= size(ann)) then
                        if (ann(nodes(st)%a)%callee == CALLEE_STMT_FN) then
                            if (mentions_name(st, dn)) return
                            cycle
                        end if
                    end if
                end if
                started = .true.
                if (covers(f, st, dn, 0)) then
                    yes = .true.
                    return
                end if
                if (mentions_name(st, dn)) return
                if (may_leave(st)) return
            end select
        end do
    end function dummy_out

    !> The shape of dn as declared in procedure f (an N_SHAPE), if dn is an
    !> explicit-shape array whose lower bounds are 1 and whose upper bounds
    !> are fixed on entry (fixed_bound); else 0.
    integer function full_shape(f, dn) result(sh)
        integer, value :: f
        character(*), intent(in) :: dn
        integer :: q, d, e, j, sp
        sh = 0
        do q = 1, nkids(f)
            d = kid(f, q)
            if (nodes(d)%kind /= N_DECL) cycle
            do e = 1, nkids(d)
                if (nodes(kid(d, e))%name /= dn) cycle
                sh = nodes(kid(d, e))%b
                if (sh == 0) sh = nodes(d)%b
                if (sh == 0) return
                do j = 1, nkids(sh)
                    sp = kid(sh, j)
                    if (nodes(sp)%kind == N_RANGE) then
                        if (nodes(sp)%ival == 1 .or. nodes(sp)%b == 0) then
                            sh = 0
                            return
                        end if
                        if (nodes(sp)%a /= 0) then
                            if (.not. is_int_one(nodes(sp)%a)) then
                                sh = 0
                                return
                            end if
                        end if
                        sp = nodes(sp)%b
                    end if
                    if (.not. fixed_bound(f, sp)) then
                        sh = 0
                        return
                    end if
                end do
                return
            end do
        end do
    end function full_shape

    !> The upper bound of dimension j of shape sh (full_shape).
    integer function upper_of(sh, j) result(hi)
        integer, value :: sh, j
        hi = kid(sh, j)
        if (nodes(hi)%kind == N_RANGE) hi = nodes(hi)%b
    end function upper_of

    logical function is_int_one(x)
        integer, value :: x
        is_int_one = .false.
        if (x <= 0) return
        is_int_one = nodes(x)%kind == N_INT .and. nodes(x)%name == '1'
    end function is_int_one

    !> Whether bound x of an array of procedure f keeps its value through
    !> the procedure: literals, f's own named constants, and dummies f
    !> does not change (may_change), joined by operators (not a variable of
    !> a COMMON block or a module, which a procedure f calls may change).
    recursive logical function fixed_bound(f, x) result(ok)
        integer, value :: f, x
        integer :: q, d, e, args
        ok = .false.
        if (x <= 0) return
        select case (nodes(x)%kind)
        case (N_INT)
            ok = .true.
        case (N_NAME)
            do q = 1, nkids(f)
                d = kid(f, q)
                if (nodes(d)%kind /= N_DECL) cycle
                if (iand(nodes(d)%ival, int(DECL_PARAMETER, kind=i8)) == 0) cycle
                do e = 1, nkids(d)
                    if (nodes(kid(d, e))%name == nodes(x)%name) ok = .true.
                end do
            end do
            if (ok) return
            args = nodes(f)%a
            if (args <= 0) return
            do q = 1, nkids(args)
                if (nodes(kid(args, q))%kind /= N_NAME) cycle
                if (nodes(kid(args, q))%name == nodes(x)%name) ok = .not. may_change(f, nodes(x)%name)
            end do
        case (N_BINARY)
            ok = fixed_bound(f, nodes(x)%a)
            if (ok) ok = fixed_bound(f, nodes(x)%b)
        case (N_UNARY)
            ok = fixed_bound(f, nodes(x)%a)
        end select
    end function fixed_bound

    !> Whether expressions a and b are the same as written: literals, names
    !> and operators.
    recursive logical function same_expr(a, b) result(same)
        integer, value :: a, b
        same = .false.
        if (a <= 0 .or. b <= 0) return
        if (nodes(a)%kind /= nodes(b)%kind) return
        select case (nodes(a)%kind)
        case (N_INT, N_NAME)
            same = nodes(a)%name == nodes(b)%name
        case (N_BINARY)
            same = nodes(a)%op == nodes(b)%op
            if (same) same = same_expr(nodes(a)%a, nodes(b)%a)
            if (same) same = same_expr(nodes(a)%b, nodes(b)%b)
        case (N_UNARY)
            same = nodes(a)%op == nodes(b)%op .and. nodes(a)%ival == nodes(b)%ival
            if (same) same = same_expr(nodes(a)%a, nodes(b)%a)
        end select
    end function same_expr

    !> Whether statement st of procedure f gives all of dummy dn a value,
    !> on every path through it that goes on to the next statement, without
    !> using its value first: dn = e or a section of all of it (e not
    !> mentioning dn); a DO loop over all of an extent of dn whose body
    !> gives each element a value (covers_loop); an IF construct with ELSE
    !> each of whose blocks does (covers_block), the conditions not
    !> mentioning dn. dn's shape is fixed on entry (full_shape) where an
    !> element or section counts; a formatted WRITE to dn, a CHARACTER
    !> scalar, as an internal file (which it fills, the rest with blanks),
    !> without IOSTAT=, IOMSG= or ERR=, after an error of which it would
    !> not have been given a value, nor dn among its items or format. one:
    !> a name known to be 1 there (an arm of IF (n == 1)), so that x(1) is
    !> all of x(n); 0 if none.
    recursive logical function covers(f, st, dn, one) result(yes)
        integer, value :: f, st, one
        character(*), intent(in) :: dn
        integer :: x, sh, j, rg, arm, c, nm, id
        yes = .false.
        if (st <= 0) return
        select case (nodes(st)%kind)
        case (N_PRINT)
            x = nodes(st)%b
            if (x <= 0) return
            if (nodes(x)%kind /= N_NAME .or. nodes(x)%name /= dn) return
            if (nodes(st)%name /= 'parens' .or. nodes(st)%a <= 0) return
            if (nodes(st)%c /= 0 .or. nodes(st)%op /= 0 .or. nodes(st)%branches /= 0) return
            if (mentions_name(nodes(st)%a, dn) .or. mentions_name(nodes(st)%modes, dn)) return
            do j = 1, nkids(st)
                if (mentions_name(kid(st, j), dn)) return
            end do
            id = find_in(dn, uscope(f))
            if (id == 0) return
            yes = syms(id)%t%ty == TT_CHAR .and. syms(id)%t%rank == 0
        case (N_ASSIGN)
            x = nodes(st)%a
            if (x <= 0) return
            if (mentions_name(nodes(st)%b, dn)) return
            if (nodes(x)%kind == N_NAME) then
                yes = nodes(x)%name == dn
                return
            end if
            if (nodes(x)%kind /= N_CALL .or. nodes(x)%name /= dn) return
            sh = full_shape(f, dn)
            if (sh == 0) return
            if (nkids(sh) /= nkids(x)) return
            do j = 1, nkids(x)
                rg = kid(x, j)
                if (nodes(rg)%kind == N_RANGE) then
                    ! (A triplet over all of the extent: 1:hi, :, 1:.)
                    if (nodes(rg)%ival == 1) return
                    if (nodes(rg)%a /= 0) then
                        if (.not. is_int_one(nodes(rg)%a)) return
                    end if
                    if (nodes(rg)%b /= 0) then
                        if (.not. same_expr(nodes(rg)%b, upper_of(sh, j))) return
                    end if
                    if (nodes(rg)%c /= 0) then
                        if (.not. is_int_one(nodes(rg)%c)) return
                    end if
                else
                    ! (x(1) where the extent is a name known to be 1.)
                    if (one == 0 .or. .not. is_int_one(rg)) return
                    nm = upper_of(sh, j)
                    if (nodes(nm)%kind /= N_NAME) return
                    if (nodes(nm)%name /= nodes(one)%name) return
                end if
            end do
            yes = .true.
        case (N_DO)
            sh = full_shape(f, dn)
            if (sh == 0) return
            yes = covers_loop(f, st, dn, sh, [integer ::])
        case (N_IF)
            if (nodes(st)%ival == 1) return
            if (nodes(kid(st, nkids(st)))%a /= 0) return
            do j = 1, nkids(st)
                arm = kid(st, j)
                c = nodes(arm)%a
                if (c /= 0) then
                    if (mentions_name(c, dn)) return
                end if
                if (.not. covers_block(f, arm, dn, equals_one(c))) return
            end do
            yes = .true.
        end select
    end function covers

    !> The N_NAME n of a condition n == 1 (or 1 == n), else 0.
    integer function equals_one(c) result(nm)
        integer, value :: c
        nm = 0
        if (c <= 0) return
        if (nodes(c)%kind /= N_BINARY .or. nodes(c)%op /= OP_EQ) return
        if (nodes(nodes(c)%a)%kind == N_NAME .and. is_int_one(nodes(c)%b)) then
            nm = nodes(c)%a
        else if (nodes(nodes(c)%b)%kind == N_NAME .and. is_int_one(nodes(c)%a)) then
            nm = nodes(c)%b
        end if
    end function equals_one

    !> Whether the statements of block b give all of dn a value before
    !> anything uses it (covers), or stop the program first (STOP, ERROR
    !> STOP), none before leaving or jumping.
    recursive logical function covers_block(f, b, dn, one) result(yes)
        integer, value :: f, b, one
        character(*), intent(in) :: dn
        integer :: j, st
        yes = .false.
        do j = 1, nkids(b)
            st = kid(b, j)
            if (covers(f, st, dn, one)) then
                yes = .true.
                return
            end if
            if (nodes(st)%kind == N_STOP .and. nodes(st)%ival /= 2) then
                if (mentions_name(st, dn)) return
                yes = .true.
                return
            end if
            if (mentions_name(st, dn)) return
            if (may_leave(st)) return
            if (has_exit(st)) return
        end do
    end function covers_block

    !> Whether DO loop st, inside the loops outer, gives every element of
    !> dn (of shape sh) a value: each of the loops runs from 1, step 1; the
    !> body, which mentions dn nowhere else, is either an assignment
    !> dn(i, j, ...) = e, e not mentioning dn, whose subscripts are the
    !> variables of the loops, each once, each loop running to the upper
    !> bound of its dimension as declared; or a loop doing the same; with
    !> nothing before it that may leave the loop (RETURN, GO TO, EXIT,
    !> CYCLE).
    recursive logical function covers_loop(f, st, dn, sh, outer) result(yes)
        integer, value :: f, st, sh
        character(*), intent(in) :: dn
        !> The DO loops it is in, outermost first.
        integer, intent(in) :: outer(:)
        integer :: j, k, q, x, body, hit, v, m
        integer, allocatable :: loops(:)
        yes = .false.
        if (nodes(st)%kind /= N_DO) return
        v = nodes(st)%a
        if (v <= 0) return
        if (nodes(v)%kind /= N_NAME) return
        if (.not. is_int_one(nodes(st)%b)) return
        if (nodes(st)%d /= 0) then
            if (.not. is_int_one(nodes(st)%d)) return
        end if
        loops = [outer, st]
        hit = 0
        do j = 1, nkids(st)
            body = kid(st, j)
            if (.not. mentions_name(body, dn)) then
                if (hit == 0) then
                    if (may_leave(body) .or. has_exit(body)) return
                end if
                cycle
            end if
            if (hit /= 0) return
            hit = body
            if (nodes(body)%kind == N_DO) then
                if (.not. covers_loop(f, body, dn, sh, loops)) return
            else if (nodes(body)%kind == N_ASSIGN) then
                x = nodes(body)%a
                if (nodes(x)%kind /= N_CALL .or. nodes(x)%name /= dn) return
                if (mentions_name(nodes(body)%b, dn)) return
                if (nkids(x) /= nkids(sh) .or. nkids(x) /= size(loops)) return
                do k = 1, nkids(x)
                    if (nodes(kid(x, k))%kind /= N_NAME) return
                    m = 0
                    do q = 1, size(loops)
                        if (nodes(nodes(loops(q))%a)%name == nodes(kid(x, k))%name) then
                            if (m /= 0) return
                            m = loops(q)
                        end if
                    end do
                    if (m == 0) return
                    if (.not. same_expr(nodes(m)%c, upper_of(sh, k))) return
                    ! (Each loop's variable in one subscript only.)
                    do q = 1, k - 1
                        if (nodes(kid(x, q))%name == nodes(kid(x, k))%name) return
                    end do
                end do
            else
                return
            end if
        end do
        yes = hit /= 0
    end function covers_loop

    !> Whether statement n has an EXIT or CYCLE (which may skip the rest of
    !> a loop).
    recursive logical function has_exit(n) result(yes)
        integer, value :: n
        integer :: j
        yes = .false.
        if (n <= 0 .or. n > size(nodes)) return
        select case (nodes(n)%kind)
        case (N_EXIT, N_CYCLE)
            yes = .true.
            return
        end select
        do j = 1, nkids(n)
            if (has_exit(kid(n, j))) then
                yes = .true.
                return
            end if
        end do
    end function has_exit

    !> Whether statement n may return, or jump (GO TO, arithmetic IF).
    recursive logical function may_leave(n) result(yes)
        integer, value :: n
        integer :: j
        yes = .false.
        if (n <= 0 .or. n > size(nodes)) return
        select case (nodes(n)%kind)
        case (N_RETURN, N_GOTO, N_ARITH_IF)
            yes = .true.
            return
        end select
        do j = 1, nkids(n)
            if (may_leave(kid(n, j))) then
                yes = .true.
                return
            end if
        end do
    end function may_leave

    !> Whether dummy argument dn of procedure f (not given an INTENT), which
    !> is not INTENT(IN) or INTENT(OUT), can be declared INTENT(INOUT): every
    !> call changes it, so that its actual argument must be a variable
    !> anyway. A statement of the body itself (not in a construct) assigns
    !> it or a part of it, or makes it a DO variable, and none before that
    !> may return or jump (no RETURN, GO TO or arithmetic IF in it). A
    !> data object, not POINTER (whose INTENT is its association), VALUE or
    !> a procedure. Where changed only sometimes, a caller may pass a
    !> constant, which INTENT(INOUT) would not allow.
    logical function dummy_inout(f, dn) result(yes)
        integer, value :: f
        character(*), intent(in) :: dn
        integer :: q, e, d, id, st
        integer(i8), parameter :: bad = int(DECL_POINTER + DECL_VALUE + DECL_EXTERNAL + DECL_INTENT_IN + &
                                            DECL_INTENT_OUT + DECL_INTENT_INOUT, kind=i8)
        logical :: started
        yes = .false.
        if (f <= 0 .or. f > size(uscope)) return
        if (nodes(f)%kind /= N_FUNCTION .or. uscope(f) == 0) return
        if (dn == '*') return
        id = find_in(dn, uscope(f))
        if (id == 0) return
        if (syms(id)%what /= W_VAR) return
        started = .false.
        do q = 1, nkids(f)
            st = kid(f, q)
            select case (nodes(st)%kind)
            case (N_CONTAINS)
                return
            case (N_DECL)
                do e = 1, nkids(st)
                    d = kid(st, e)
                    if (nodes(d)%name /= dn) cycle
                    if (iand(nodes(st)%ival, bad) /= 0) return
                    if (nodes(st)%op == BASE_PROCEDURE) return
                end do
            case (N_USE, N_IMPLICIT_NONE, N_TYPEDEF, N_ACCESS, N_ATTR, N_DATA, N_INTERFACE, N_ENUM_TYPE, &
                  N_EQUIV, N_COMMON, N_NAMELIST)
            case default
                if (.not. started .and. nodes(st)%kind == N_ASSIGN) then
                    ! (A statement function's definition.)
                    if (nodes(st)%a > 0 .and. nodes(st)%a <= size(ann)) then
                        if (ann(nodes(st)%a)%callee == CALLEE_STMT_FN) cycle
                    end if
                end if
                started = .true.
                select case (nodes(st)%kind)
                case (N_ASSIGN, N_DO)
                    if (based_on(nodes(st)%a, dn)) then
                        yes = .true.
                        return
                    end if
                end select
                if (may_leave(st)) return
            end select
        end do
    end function dummy_inout

    !> Whether designator x is variable dn or a part of it (an element,
    !> section, component or substring).
    recursive logical function based_on(x, dn) result(same)
        integer, value :: x
        character(*), intent(in) :: dn
        same = .false.
        if (x <= 0 .or. x > size(nodes)) return
        select case (nodes(x)%kind)
        case (N_NAME, N_CALL)
            same = nodes(x)%name == dn
        case (N_COMPONENT, N_SUBSTR)
            same = based_on(nodes(x)%a, dn)
        end select
    end function based_on

    !> Whether the body of procedure f may change its dummy dn: assign to
    !> it (or to an element, component or substring), read it, use it as a
    !> DO variable, allocate, deallocate or nullify it, name it in an
    !> ASSOCIATE or SELECT TYPE selector, or pass it to a procedure, unless
    !> that is an intrinsic function, a statement function, or an external
    !> procedure of the program whose body does not change the dummy it
    !> goes to (followed through calls; a cycle of calls counts as a
    !> change). Internal procedures count as part of the body.
    recursive logical function may_change(f, dn) result(ch)
        integer, value :: f
        character(*), intent(in) :: dn
        integer :: k
        do k = 1, size(din_proc)
            if (din_proc(k) == f .and. din_name(k)%s == dn) then
                ch = din_state(k) /= 3
                return
            end if
        end do
        din_proc = [din_proc, f]
        din_state = [din_state, 1]
        din_name = [din_name, why_t(dn)]
        k = size(din_proc)
        ch = walk(f)
        din_state(k) = merge(2, 3, ch)
    contains
        recursive logical function walk(n) result(found)
            integer, value :: n
            integer :: q, x
            found = .false.
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_ASSIGN, N_PTR_ASSIGN, N_DO)
                found = base_is(nodes(n)%a)
            case (N_IOCTL)
                ! (The specifiers given a value: IOSTAT=, IOMSG= and
                ! NEWUNIT=; of INQUIRE, all but UNIT=, FILE= and ID=.)
                do q = 1, nkids(n)
                    x = kid(n, q)
                    if (.not. allocated(nodes(x)%name)) then
                        if (base_is(x)) found = .true.
                    else if (nodes(n)%name == 'inquire') then
                        select case (nodes(x)%name)
                        case ('unit', 'file', 'id')
                        case default
                            if (base_is(x)) found = .true.
                        end select
                    else
                        select case (nodes(x)%name)
                        case ('iostat', 'iomsg', 'newunit')
                            if (base_is(x)) found = .true.
                        end select
                    end if
                end do
            case (N_READ, N_ALLOCATE, N_DEALLOCATE, N_NULLIFY)
                do q = 1, nkids(n)
                    if (base_is(kid(n, q))) found = .true.
                end do
                if (nodes(n)%kind == N_READ) found = found .or. base_is(nodes(n)%c) .or. base_is(nodes(n)%op) .or. &
                                                   base_is(int(nodes(n)%ival))
            case (N_PRINT)
                ! (An internal file written, IOSTAT= and IOMSG=.)
                found = base_is(nodes(n)%b) .or. base_is(nodes(n)%c) .or. base_is(nodes(n)%op)
            case (N_CALL_STMT)
                if (nodes(n)%a > 0) then
                    ! (CALL obj%binding(...).)
                    found = .true.
                    return
                end if
                do q = 1, nkids(n)
                    if (base_is(kid(n, q))) then
                        if (.not. callee_keeps(n, q)) found = .true.
                    end if
                end do
            case (N_CALL)
                if (nodes(n)%name /= dn .and. is_reference(n)) then
                    do q = 1, nkids(n)
                        x = kid(n, q)
                        select case (nodes(x)%kind)
                        case (N_NAME, N_KWARG, N_CALL, N_COMPONENT, N_SUBSTR)
                            if (base_is(x)) then
                                if (.not. callee_keeps(n, q)) found = .true.
                            end if
                        end select
                    end do
                end if
            case (N_ASSOCIATE)
                ! (An associate name of it, or of a part of it, may change
                ! it.)
                if (nodes(n)%a > 0) then
                    do q = 1, nkids(nodes(n)%a)
                        if (base_is(nodes(kid(nodes(n)%a, q))%a)) found = .true.
                    end do
                end if
            case (N_SELECT_TYPE, N_SELECT_RANK)
                found = base_is(nodes(n)%a)
            end select
            if (found) return
            found = walk(nodes(n)%a) .or. walk(nodes(n)%b) .or. walk(nodes(n)%d)
            if (.not. found .and. nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) &
                found = walk(nodes(n)%c)
            if (found) return
            do q = 1, nkids(n)
                if (walk(kid(n, q))) then
                    found = .true.
                    return
                end if
            end do
        end function walk

        !> Whether n, name(...), references a procedure that may change its
        !> arguments: not an intrinsic or statement function, nor an element
        !> or section of an array of f (a name f declares with a shape).
        logical function is_reference(n) result(yes)
            integer, value :: n
            integer :: q, e, d
            yes = .false.
            if (n <= size(ann)) then
                if (ann(n)%callee == CALLEE_INTRINSIC .or. ann(n)%callee == CALLEE_STMT_FN) return
                if (ann(n)%callee == CALLEE_PROC) then
                    yes = .true.
                    return
                end if
            end if
            do q = 1, nkids(f)
                d = kid(f, q)
                if (nodes(d)%kind /= N_DECL) cycle
                do e = 1, nkids(d)
                    if (nodes(kid(d, e))%name /= nodes(n)%name) cycle
                    if (nodes(kid(d, e))%b /= 0 .or. nodes(d)%b /= 0) return
                end do
            end do
            yes = .true.
        end function is_reference

        !> Whether CALL n (or function reference n) leaves its argument q
        !> unchanged: an external procedure of the program with a body
        !> whose dummy it goes to is INTENT(IN) or VALUE, or not changed.
        recursive logical function callee_keeps(n, q) result(keeps)
            integer, value :: n, q
            integer :: g, args, j, v, d, e
            character(:), allocatable :: dummy
            keeps = .false.
            if (file_root <= 0) return
            ! (Not a name an internal procedure of f may have.)
            do j = 1, nkids(f)
                if (nodes(kid(f, j))%kind == N_CONTAINS) return
            end do
            g = 0
            do j = 1, nkids(file_root)
                v = kid(file_root, j)
                if (nodes(v)%kind == N_FUNCTION .and. (nodes(v)%op == 1 .eqv. nodes(n)%kind == N_CALL_STMT)) then
                    if (nodes(v)%name == nodes(n)%name) g = v
                end if
            end do
            if (g == 0) return
            ! (A library's procedure calling one of the program: unknown,
            ! as when the library is written alone, so that its INTENTs
            ! are the same in both.)
            if (allocated(lib_part)) then
                if (f <= size(lib_part) .and. g <= size(lib_part)) then
                    if (lib_part(f) .and. .not. lib_part(g)) return
                end if
            end if
            args = nodes(g)%a
            if (args <= 0) return
            v = kid(n, q)
            if (nodes(v)%kind == N_KWARG) then
                dummy = nodes(v)%name
            else
                do j = 1, q - 1
                    if (nodes(kid(n, j))%kind == N_KWARG) return
                end do
                if (q > nkids(args)) return
                if (nodes(kid(args, q))%kind /= N_NAME) return
                dummy = nodes(kid(args, q))%name
            end if
            ! (Its declared INTENT(IN) or VALUE.)
            do j = 1, nkids(g)
                d = kid(g, j)
                if (nodes(d)%kind /= N_DECL) cycle
                do e = 1, nkids(d)
                    if (nodes(kid(d, e))%name /= dummy) cycle
                    if (iand(nodes(d)%ival, int(DECL_INTENT_IN + DECL_VALUE, kind=i8)) /= 0) then
                        keeps = .true.
                        return
                    end if
                    if (iand(nodes(d)%ival, int(DECL_INTENT_OUT + DECL_INTENT_INOUT, kind=i8)) /= 0) return
                end do
            end do
            if (.not. body_of(g)) return
            keeps = .not. may_change(g, dummy)
        end function callee_keeps

        recursive logical function base_is(x) result(same)
            integer, value :: x
            same = .false.
            if (x <= 0 .or. x > size(nodes)) return
            select case (nodes(x)%kind)
            case (N_NAME, N_CALL)
                same = nodes(x)%name == dn
            case (N_COMPONENT, N_SUBSTR, N_KWARG)
                same = base_is(nodes(x)%a)
            end select
        end function base_is
    end function may_change

    !> Whether procedure node f has executable statements.
    logical function body_of(f) result(yes)
        integer, value :: f
        integer :: q
        yes = .false.
        do q = 1, nkids(f)
            select case (nodes(kid(f, q))%kind)
            case (N_USE, N_IMPLICIT_NONE, N_DECL, N_TYPEDEF, N_ACCESS, N_ATTR, N_DATA, N_INTERFACE, N_ENUM_TYPE, &
                  N_EQUIV, N_COMMON, N_NAMELIST, N_CONTAINS)
            case default
                yes = .true.
                return
            end select
        end do
    end function body_of

    !> Whether the tree under n has the name nm.
    recursive logical function mentions_name(n, nm) result(yes)
        integer, value :: n
        character(*), intent(in) :: nm
        integer :: j
        yes = .false.
        if (n <= 0 .or. n > size(nodes)) return
        if (allocated(nodes(n)%name)) then
            if (nodes(n)%name == nm) then
                yes = .true.
                return
            end if
        end if
        if (mentions_name(nodes(n)%a, nm) .or. mentions_name(nodes(n)%b, nm) .or. mentions_name(nodes(n)%d, nm)) then
            yes = .true.
            return
        end if
        if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) then
            if (mentions_name(nodes(n)%c, nm)) then
                yes = .true.
                return
            end if
        end if
        do j = 1, nkids(n)
            if (mentions_name(kid(n, j), nm)) then
                yes = .true.
                return
            end if
        end do
    end function mentions_name

    !> The value of e, a constant INTEGER expression in unit u (named
    !> constants of u and its hosts), where known (ok).
    subroutine unit_const_int(e, u, v, ok)
        integer, value :: e, u
        integer(i8), intent(out) :: v
        logical, intent(out) :: ok
        v = 0
        ok = .false.
        if (u <= 0 .or. u > size(uscope)) return
        if (uscope(u) == 0) return
        call const_int(e, uscope(u), v, ok)
    end subroutine unit_const_int

    integer function add_sym(name, scope, what) result(id)
        character(*), intent(in) :: name
        integer, value :: scope, what
        type(tsym_t), allocatable :: tmp(:)
        if (nsym == size(syms)) then
            allocate (tmp(2*nsym))
            tmp(1:nsym) = syms(1:nsym)
            call move_alloc(tmp, syms)
        end if
        nsym = nsym + 1
        id = nsym
        syms(id)%name = name
        syms(id)%scope = scope
        syms(id)%what = what
        syms(id)%t = tinfo_t()
        syms(id)%known = .false.
        syms(id)%value = 0
        syms(id)%elemental = .false.
        syms(id)%stmt_fn = .false.
        syms(id)%inner = 0
        syms(id)%pnode = 0
        syms(id)%enum_n = 0
        syms(id)%alloc = .false.
        syms(id)%pdt = .false.
        syms(id)%tpscope = 0
    end function add_sym

    !> Name in scope s only: the symbol declared last. (Through an index:
    !> programs of a thousand procedures have hundreds of thousands of
    !> symbols.)
    integer function find_in(name, s) result(id)
        character(*), intent(in) :: name
        integer, value :: s
        integer :: e, k
        if (nsym_indexed > nsym .or. .not. allocated(sym_head)) call rebuild_sym_index()
        do while (nsym_indexed < nsym)
            nsym_indexed = nsym_indexed + 1
            call index_sym(nsym_indexed)
        end do
        id = 0
        e = sym_head(sym_hash(s, name, size(sym_head)))
        do while (e > 0)
            k = sym_ent(e)
            if (k > id) then
                if (syms(k)%scope == s) then
                    if (syms(k)%name == name) id = k
                end if
            end if
            e = sym_next(e)
        end do
    end function find_in

    !> Symbol id into the index under its present scope and name: after
    !> add_sym (done by find_in), and after renaming a symbol.
    subroutine index_sym(id)
        integer, value :: id
        integer :: h
        integer, allocatable :: t(:)
        if (.not. allocated(sym_head)) call rebuild_sym_index()
        if (id > nsym_indexed) return
        if (2*nsym_ent > 3*size(sym_head)) then
            call rebuild_sym_index()
            return
        end if
        if (nsym_ent == size(sym_ent)) then
            allocate (t(2*size(sym_ent)))
            t(1:nsym_ent) = sym_ent(1:nsym_ent)
            call move_alloc(t, sym_ent)
            allocate (t(2*size(sym_next)))
            t(1:nsym_ent) = sym_next(1:nsym_ent)
            call move_alloc(t, sym_next)
        end if
        nsym_ent = nsym_ent + 1
        h = sym_hash(syms(id)%scope, syms(id)%name, size(sym_head))
        sym_ent(nsym_ent) = id
        sym_next(nsym_ent) = sym_head(h)
        sym_head(h) = nsym_ent
    end subroutine index_sym

    !> The index of symbols made again, for symbols 1..nsym, with room for
    !> twice as many.
    subroutine rebuild_sym_index()
        integer :: n, id
        n = 1024
        do while (n < 2*nsym)
            n = 2*n
        end do
        if (allocated(sym_head)) deallocate (sym_head, sym_ent, sym_next)
        allocate (sym_head(n), sym_ent(n), sym_next(n))
        sym_head = 0
        nsym_ent = 0
        nsym_indexed = nsym
        do id = 1, nsym
            call index_sym(id)
        end do
    end subroutine rebuild_sym_index

    !> The bucket (1..n, n a power of 2) of scope sc and name s.
    pure integer function sym_hash(sc, s, n) result(h)
        integer, intent(in) :: sc, n
        character(*), intent(in) :: s
        integer(i8) :: x
        integer :: i
        x = int(sc, kind=i8)
        do i = 1, len(s)
            x = iand(x*31_i8 + ichar(s(i:i)), int(z'3FFFFFFF', kind=i8))
        end do
        h = int(iand(x, int(n - 1, kind=i8))) + 1
    end function sym_hash

    !> Name in scope s or its hosts.
    integer function lookup(name, s) result(id)
        character(*), intent(in) :: name
        integer, value :: s
        integer :: sc
        sc = s
        do while (sc > 0)
            id = find_in(name, sc)
            if (id > 0) return
            sc = parent_of(sc)
        end do
        id = 0
    end function lookup

    ! ------------------------------------------------------------------ units
    subroutine setup_module(m)
        integer, value :: m
        integer :: s, id, j, f
        cur_top = m
        s = new_scope(1)
        call proc_scope_set(m, s)
        id = add_sym(nodes(m)%name, 1, W_MODULE)
        syms(id)%inner = s
        cur_scope = s
        call declare_spec(m, s)
        ! The specification part's expressions (initializers) are typed now.
        nlabels = 0
        do j = 1, nkids(m)
            if (nodes(kid(m, j))%kind /= N_FUNCTION) call type_stmt(kid(m, j))
        end do
        do j = 1, nkids(m)
            f = kid(m, j)
            if (nodes(f)%kind /= N_FUNCTION) cycle
            cur_top = f
            call setup_procedure(f, s)
        end do
    end subroutine setup_module

    !> The scope of procedure f inside scope host: its declarations, and its
    !> symbol in host with its result type.
    recursive subroutine setup_procedure(f, host)
        integer, value :: f, host
        integer :: s, id, r
        character(:), allocatable :: rname
        s = new_scope(host)
        call proc_scope_set(f, s)
        cur_scope = s
        if (nodes(f)%op == 1) then
            id = add_sym(nodes(f)%name, host, W_SUB)
        else
            id = add_sym(nodes(f)%name, host, W_FUNC)
        end if
        syms(id)%elemental = iand(nodes(f)%ival, int(FN_ELEMENTAL, kind=i8)) /= 0
        ! (BIND(C) units are copied as written, keeping it.)
        if (iand(nodes(f)%ival, int(FN_BIND, kind=i8)) /= 0) call fail(f, 'BIND(C) is not translated yet')
        syms(id)%pnode = f
        syms(id)%inner = s
        if (nodes(f)%op /= 1) then
            ! The result variable: the RESULT name, or the function's own.
            rname = nodes(f)%name
            if (nodes(f)%b /= 0) rname = nodes(nodes(f)%b)%name
            if (nodes(f)%c /= 0) then
                r = add_sym(rname, s, W_VAR)
                call prefix_type(f, s, syms(r)%t)
            end if
        end if
        call declare_spec(f, s)
        call implicit_dummies()
        if (nodes(f)%op /= 1) then
            r = find_in(rname, s)
            if (r == 0 .and. implicit_on(s)) r = add_implicit(rname, s, W_VAR)
            if (r == 0) then
                call fail(f, 'the result of function "'//nodes(f)%name//'" has no declared type')
            else
                syms(id)%t = syms(r)%t
            end if
        end if
        call setup_internals(f, s)
        cur_scope = host
    contains
        !> The dummies f does not declare or call, where implicit typing
        !> applies: variables of their implicit types, which the output
        !> declares (as gfortran requires under IMPLICIT NONE), also one
        !> never used, and one named as an external procedure of the file
        !> (KA, a dummy of PLCOPY, and SUBROUTINE KA).
        subroutine implicit_dummies()
            integer :: j, q, d
            logical :: called
            if (nodes(f)%a <= 0 .or. .not. implicit_on(s)) return
            do j = 1, nkids(nodes(f)%a)
                d = kid(nodes(f)%a, j)
                if (nodes(d)%kind /= N_NAME) cycle
                if (nodes(d)%name == '*' .or. find_in(nodes(d)%name, s) /= 0) cycle
                called = .false.
                do q = 1, nkids(f)
                    if (nodes(kid(f, q))%kind == N_CONTAINS) exit
                    if (calls_name(kid(f, q), nodes(d)%name)) then
                        called = .true.
                        exit
                    end if
                end do
                if (.not. called) d = add_implicit(nodes(d)%name, s, W_VAR)
            end do
        end subroutine implicit_dummies

        !> Whether nm is called under n: CALL nm, or nm(...) (not an array:
        !> f does not declare it).
        recursive logical function calls_name(n, nm) result(yes)
            integer, value :: n
            character(*), intent(in) :: nm
            integer :: q
            yes = .false.
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_CALL_STMT, N_CALL)
                if (allocated(nodes(n)%name)) yes = nodes(n)%name == nm
            end select
            if (yes) return
            yes = calls_name(nodes(n)%a, nm)
            if (.not. yes) yes = calls_name(nodes(n)%b, nm)
            if (.not. yes) yes = calls_name(nodes(n)%c, nm)
            if (.not. yes) yes = calls_name(nodes(n)%d, nm)
            if (yes) return
            do q = 1, nkids(n)
                if (calls_name(kid(n, q), nm)) then
                    yes = .true.
                    return
                end if
            end do
        end function calls_name
    end subroutine setup_procedure

    recursive subroutine setup_internals(u, s)
        integer, value :: u, s
        integer :: j, c, k
        do j = 1, nkids(u)
            c = kid(u, j)
            if (nodes(c)%kind /= N_CONTAINS) cycle
            do k = 1, nkids(c)
                call setup_procedure(kid(c, k), s)
            end do
        end do
        cur_scope = s
    end subroutine setup_internals

    !> The type of a function from its prefix (INTEGER FUNCTION f, ...).
    recursive subroutine prefix_type(f, s, t)
        integer, value :: f, s
        type(tinfo_t), intent(out) :: t
        integer :: d
        d = nodes(f)%d
        select case (nodes(f)%c)
        case (BASE_CHARACTER)
            t%ty = TT_CHAR
            t%kind = 1
        case (BASE_DERIVED)
            t%ty = TT_DERIVED
            t%dt = nodes(d)%name
            t%dts = lookup(t%dt, s)
            if (t%dts == 0) then
                call fail(f, 'type "'//t%dt//'" is not known here')
            else
                ! (The type's own symbol, not a copy made by USE.)
                t%dts = syms(t%dts)%t%dts
            end if
        case default
            call base_type(nodes(f)%c, d, s, f, t)
        end select
    end subroutine prefix_type

    !> An intrinsic base type with kind expression kexpr (0 for the default).
    recursive subroutine base_type(base, kexpr, s, at, t)
        integer, value :: base, kexpr, s, at
        type(tinfo_t), intent(inout) :: t
        integer(i8) :: k
        logical :: ok
        select case (base)
        case (BASE_INTEGER); t%ty = TT_INT; t%kind = 4
        case (BASE_REAL); t%ty = TT_REAL; t%kind = 4
        case (BASE_DOUBLE); t%ty = TT_REAL; t%kind = 8
        case (BASE_COMPLEX); t%ty = TT_COMPLEX; t%kind = 4
        case (BASE_DCOMPLEX); t%ty = TT_COMPLEX; t%kind = 8
        case (BASE_LOGICAL); t%ty = TT_LOGICAL; t%kind = 4
        case (BASE_CHARACTER); t%ty = TT_CHAR; t%kind = 1
        case default
            call fail(at, 'this kind of declaration is not translated yet')
            return
        end select
        if (kexpr /= 0 .and. base /= BASE_DOUBLE .and. base /= BASE_DCOMPLEX .and. base /= BASE_CHARACTER) then
            call note_kind_name(kexpr, s, t%ty)
            call const_int(kexpr, s, k, ok)
            if (.not. ok) then
                call fail(kexpr, 'a kind that is not a known constant is not translated yet')
                return
            end if
            t%kind = int(k)
        end if
    end subroutine base_type

    !> The specification statements of unit u, into scope s.
    recursive subroutine declare_spec(u, s)
        integer, value :: u, s
        integer :: j, st
        do j = 1, nkids(u)
            st = kid(u, j)
            select case (nodes(st)%kind)
            case (N_USE)
                ! (A submodule's USE of a module set up later: when the
                ! procedure's body is typed, see type_unit_body.)
                if (nodes(st)%c == 1 .and. find_in(nodes(st)%name, 1) == 0) cycle
                call use_module(st, s)
            case (N_IMPLICIT_NONE)
                call implicit_stmt(st, s)
            case (N_DECL)
                call declare(st, s)
            case (N_TYPEDEF)
                if (nodes(st)%d == 1) then
                    call fail(st, 'BIND(C) is not translated yet')
                    cycle
                end if
                call declare_type(st, s)
            case (N_INTERFACE)
                call declare_interface(st, s)
            case (N_ENUM_TYPE)
                call declare_enum(st, s)
            case (N_NAMELIST)
                block
                    integer :: g, id
                    do g = 1, nkids(st)
                        if (find_in(nodes(kid(st, g))%name, s) /= 0) cycle
                        id = add_sym(nodes(kid(st, g))%name, s, W_NAMELIST)
                    end do
                end block
            end select
        end do
    end subroutine declare_spec

    !> IMPLICIT NONE, or IMPLICIT type (letters), in scope s.
    subroutine implicit_stmt(st, s)
        integer, value :: st, s
        integer :: j, r, l
        type(tinfo_t) :: t
        if (iand(int(nodes(st)%ival), IMPLICIT_MAP) == 0) then
            if (iand(int(nodes(st)%ival), IMPLICIT_NONE_TYPE) /= 0) imp_state(s) = 1
            return
        end if
        imp_state(s) = 2
        do j = 1, nkids(st)
            r = kid(st, j)
            t = tinfo_t()
            call base_type(nodes(r)%op, nodes(r)%a, s, r, t)
            if (t%ty == TT_NONE) return
            if (t%ty == TT_CHAR) then
                call fail(r, 'IMPLICIT CHARACTER is not translated yet')
                return
            end if
            do l = iachar(nodes(r)%name(1:1)) - iachar('a') + 1, iachar(nodes(r)%name(2:2)) - iachar('a') + 1
                imp_ty(l, s) = t%ty
                imp_kind(l, s) = t%kind
            end do
        end do
    end subroutine implicit_stmt

    !> A generic interface of module procedures (named, an operator or
    !> assignment); interface bodies are not translated yet.
    subroutine declare_interface(st, s)
        integer, value :: st, s
        integer :: j, id
        if (nodes(st)%op == 1 .or. len(nodes(st)%name) == 0) then
            call fail(st, 'interface bodies are not translated yet')
            return
        end if
        do j = 1, nkids(st)
            if (nodes(kid(st, j))%kind /= N_NAME) then
                call fail(st, 'interface bodies are not translated yet')
                return
            end if
        end do
        if (find_in(nodes(st)%name, s) /= 0) then
            call fail(st, 'a generic interface given in two blocks is not translated yet')
            return
        end if
        id = add_sym(nodes(st)%name, s, W_GENERIC)
        syms(id)%inner = s
        syms(id)%pnode = st
    end subroutine declare_interface

    !> The Fortran backend: USE statement st in scope s: the module's public
    !> names (only those listed with ONLY, under their local names) become
    !> visible in s. Of the intrinsic modules, only ISO_FORTRAN_ENV is
    !> translated; USE of another makes the unit untranslatable.
    subroutine use_module(st, s)
        integer, value :: st, s
        integer :: m, ms, i, k, id, n
        character(:), allocatable :: mname
        mname = nodes(st)%name
        if (mname == 'iso_fortran_env') then
            call intrinsic_module_env(st, s)
            return
        end if
        if (nodes(st)%op == 1) then
            call fail(st, 'intrinsic module "'//mname//'" is not translated yet')
            return
        end if
        m = find_in(mname, 1)
        if (m == 0) then
            call fail(st, 'module "'//mname//'" is not in the program')
            return
        end if
        if (syms(m)%what /= W_MODULE) then
            call fail(st, 'module "'//mname//'" is not in the program')
            return
        end if
        ms = syms(m)%inner
        if (nodes(st)%ival == 1) then
            ! ONLY: the names listed, renamed or not.
            do i = 1, nkids(st)
                k = kid(st, i)
                n = find_in(module_name_of(k), ms)
                if (n == 0) then
                    call fail(k, '"'//module_name_of(k)//'" is not found in module "'//mname//'"')
                    cycle
                end if
                id = add_sym(nodes(k)%name, s, 0)
                syms(id) = syms(n)
                syms(id)%name = nodes(k)%name
                syms(id)%scope = s
                syms(id)%used = .true.
            end do
            return
        end if
        do i = 1, nsym
            if (syms(i)%scope /= ms) cycle
            id = add_sym(syms(i)%name, s, 0)
            syms(id) = syms(i)
            syms(id)%scope = s
            syms(id)%used = .true.
            ! A rename: the local name for the module's.
            do k = 1, nkids(st)
                if (module_name_of(kid(st, k)) == syms(i)%name) then
                    syms(id)%name = nodes(kid(st, k))%name
                    call index_sym(id)
                end if
            end do
        end do
    contains
        function module_name_of(k) result(nm)
            integer, value :: k
            character(:), allocatable :: nm
            nm = nodes(k)%name
            if (nodes(k)%a /= 0) nm = nodes(nodes(k)%a)%name
        end function module_name_of
    end subroutine use_module

    !> The constants of ISO_FORTRAN_ENV that kinds and units use.
    subroutine intrinsic_module_env(st, s)
        integer, value :: st, s
        character(23), parameter :: names(25) = [character(23) :: 'int8', 'int16', 'int32', 'int64', 'real32', &
                                                 'real64', 'real128', 'input_unit', 'output_unit', 'error_unit', &
                                                 'iostat_end', 'iostat_eor', 'character_storage_size', &
                                                 'logical8', 'logical16', 'logical32', 'logical64', 'real16', &
                                                 'stat_failed_image', 'stat_stopped_image', 'stat_locked', &
                                                 'stat_locked_other_image', 'stat_unlocked', 'numeric_storage_size', &
                                                 'file_storage_size']
        integer, parameter :: values(25) = [1, 2, 4, 8, 4, 8, -1, 5, 6, 0, -1, -2, 8, 1, 2, 4, 8, -2, 6001, 6000, &
                                            1, 2, 0, 32, 8]
        integer :: i, k, id
        character(:), allocatable :: want, local
        if (nodes(st)%ival == 1) then
            do k = 1, nkids(st)
                local = nodes(kid(st, k))%name
                want = local
                if (nodes(kid(st, k))%a /= 0) want = nodes(nodes(kid(st, k))%a)%name
                do i = 1, size(names)
                    if (trim(names(i)) == want) exit
                end do
                if (kinds_array(want)) then
                    call add_kinds(local)
                    cycle
                end if
                if (findloc(ENV_NAMES, want, dim=1) > 0) then
                    id = add_sym(local, s, W_FUNC)
                    syms(id)%env_fn = findloc(ENV_NAMES, want, dim=1)
                    cycle
                end if
                if (i > size(names)) then
                    if (want == 'compiler_version' .or. want == 'compiler_options') then
                        call fail(kid(st, k), 'ISO_FORTRAN_ENV procedures are not translated yet')
                    else
                        call fail(kid(st, k), '"'//want//'" of ISO_FORTRAN_ENV is not translated yet')
                    end if
                    cycle
                end if
                id = add_sym(local, s, W_PARAM)
                syms(id)%t%ty = TT_INT
                syms(id)%t%kind = 4
                syms(id)%known = .true.
                syms(id)%value = values(i)
            end do
        else
            do i = 1, size(names)
                id = add_sym(trim(names(i)), s, W_PARAM)
                syms(id)%t%ty = TT_INT
                syms(id)%t%kind = 4
                syms(id)%known = .true.
                syms(id)%value = values(i)
            end do
            call add_kinds('integer_kinds'); call add_kinds('real_kinds')
            call add_kinds('logical_kinds'); call add_kinds('character_kinds')
            do k = 1, size(ENV_NAMES)
                id = add_sym(trim(ENV_NAMES(k)), s, W_FUNC)
                syms(id)%env_fn = k
            end do
        end if
    contains
        !> Whether nm is one of the F2008 arrays of kinds.
        logical function kinds_array(nm)
            character(*), intent(in) :: nm
            kinds_array = nm == 'integer_kinds' .or. nm == 'real_kinds' .or. nm == 'logical_kinds' .or. &
                          nm == 'character_kinds'
        end function kinds_array

        !> One of them, as a named constant INTEGER array of rank 1.
        subroutine add_kinds(nm)
            character(*), intent(in) :: nm
            integer :: q
            q = add_sym(nm, s, W_PARAM)
            syms(q)%t%ty = TT_INT
            syms(q)%t%kind = 4
            syms(q)%t%rank = 1
        end subroutine add_kinds
    end subroutine intrinsic_module_env

    !> N_DECL st: its entities into scope s.
    recursive subroutine declare(st, s)
        integer, value :: st, s
        integer :: j, e, id, r, what
        type(tinfo_t) :: t
        integer(i8) :: v
        logical :: ok
        if (iand(nodes(st)%ival, int(DECL_BIND, kind=i8)) /= 0) then
            call fail(st, 'BIND(C) is not translated yet')
            return
        end if
        ! (A unit with coarrays is copied as written; gfortran builds it with
        ! -fcoarray=single.)
        do j = 1, nkids(st)
            if (nodes(kid(st, j))%kind /= N_ENTITY) cycle
            if (nodes(kid(st, j))%c /= 0) then
                call fail(kid(st, j), 'coarrays are not translated yet')
                return
            end if
        end do
        if (nodes(st)%op == BASE_TYPEOF) then
            ! (Of an entity of another unit, as by USE; the parser gives the
            ! others a type spec.) The declaration gets x's type, its kind
            ! as a number (its named constant may not be accessible here).
            call typeof_used(st, s)
            if (nodes(st)%op == BASE_TYPEOF) return
        end if
        if (iand(nodes(st)%ival, int(DECL_CLASS, kind=i8)) /= 0 .and. nodes(st)%name == '*') then
            call fail(st, 'CLASS(*) is not translated yet')
            return
        end if
        if (iand(nodes(st)%ival, int(DECL_EXTERNAL, kind=i8)) /= 0) then
            call declare_external(st, s)
            return
        end if
        if (nodes(st)%op == BASE_PROCEDURE) then
            call fail(st, 'procedure declarations are not translated yet')
            return
        end if
        if (nodes(st)%op == BASE_DERIVED) then
            t%ty = TT_DERIVED
            t%dt = nodes(st)%name
            id = lookup(t%dt, s)
            if (id == 0) then
                call fail(st, 'type "'//t%dt//'" is not known here')
                return
            end if
            if (syms(id)%what /= W_TYPE) then
                call fail(st, 'type "'//t%dt//'" is not known here')
                return
            end if
            if (syms(syms(id)%t%dts)%pdt) then
                ! A parameterized type: the instance of these values.
                id = instance(syms(id)%t%dts, st, s)
                if (id == 0) return
            end if
            t%dts = syms(id)%t%dts
            t%dt = syms(id)%t%dt
        else if (nodes(st)%op == BASE_IMPLICIT) then
            ! Attributes alone (DIMENSION x(n)): the implicit type, which the
            ! output gives the declaration (ann).
            if (.not. implicit_on(s)) then
                call fail(st, 'this kind of declaration is not translated yet')
                return
            end if
            t = implicit_tinfo(nodes(kid(st, 1))%name, s)
            do j = 2, nkids(st)
                block
                    type(tinfo_t) :: t2
                    t2 = implicit_tinfo(nodes(kid(st, j))%name, s)
                    if (t2%ty /= t%ty .or. t2%kind /= t%kind) then
                        call fail(st, 'names of different implicit types in one statement are not translated yet')
                        return
                    end if
                end block
            end do
            ann(st) = t
        else
            call base_type(nodes(st)%op, nodes(st)%a, s, st, t)
            if (t%ty == TT_NONE) return
        end if
        what = W_VAR
        if (iand(nodes(st)%ival, int(DECL_PARAMETER, kind=i8)) /= 0) what = W_PARAM
        do j = 1, nkids(st)
            e = kid(st, j)
            r = 0
            ! (Assumed rank, x(..): a shape without dimensions.)
            if (nodes(e)%b /= 0) then
                if (nodes(nodes(e)%b)%ival == 1) call fail(e, 'assumed-rank arrays are not translated yet')
            else if (nodes(st)%b /= 0) then
                if (nodes(nodes(st)%b)%ival == 1) call fail(e, 'assumed-rank arrays are not translated yet')
            end if
            if (nodes(e)%b /= 0) then
                r = nkids(nodes(e)%b)
            else if (nodes(st)%b /= 0) then
                r = nkids(nodes(st)%b)
            end if
            ! A variable named before (the result of a function with a typed
            ! prefix, say) is replaced.
            id = find_in(nodes(e)%name, s)
            if (id == 0) id = add_sym(nodes(e)%name, s, what)
            syms(id)%what = what
            syms(id)%t = t
            syms(id)%t%rank = r
            syms(id)%dnode = st
            syms(id)%alloc = iand(nodes(st)%ival, int(DECL_ALLOCATABLE, kind=i8)) /= 0
            if (what == W_PARAM .and. t%ty == TT_INT .and. r == 0 .and. nodes(e)%a /= 0) then
                call const_int(nodes(e)%a, s, v, ok)
                if (ok) then
                    syms(id)%known = .true.
                    syms(id)%value = v
                end if
            end if
        end do
    end subroutine declare

    !> TYPEOF(x) or CLASSOF(x) declaration st, x USE-associated: given x's type
    !> (st's base, kind and type name), or left with a failure.
    subroutine typeof_used(st, s)
        integer, value :: st, s
        integer :: id, tid, k, d0
        integer(i8) :: v
        logical :: ok
        id = lookup(nodes(st)%name, s)
        if (id == 0) then
            call fail(st, 'TYPEOF or CLASSOF of "'//nodes(st)%name//'", not known here, is not translated')
            return
        end if
        if (syms(id)%what /= W_VAR .and. syms(id)%what /= W_PARAM) then
            call fail(st, 'TYPEOF or CLASSOF of "'//nodes(st)%name//'" is not translated')
            return
        end if
        select case (syms(id)%t%ty)
        case (TT_INT); nodes(st)%op = BASE_INTEGER
        case (TT_REAL); nodes(st)%op = BASE_REAL
        case (TT_COMPLEX); nodes(st)%op = BASE_COMPLEX
        case (TT_LOGICAL); nodes(st)%op = BASE_LOGICAL
        case (TT_DERIVED)
            ! (Its type must be accessible here by its name.)
            tid = lookup(syms(id)%t%dt, s)
            if (tid == 0) then
                call fail(st, 'TYPEOF or CLASSOF of "'//nodes(st)%name//'", whose type is not accessible here, '// &
                          'is not translated yet')
                return
            end if
            if (syms(tid)%what /= W_TYPE) then
                call fail(st, 'TYPEOF or CLASSOF of "'//nodes(st)%name//'", whose type is not accessible here, '// &
                          'is not translated yet')
                return
            end if
            nodes(st)%op = BASE_DERIVED
            nodes(st)%name = syms(id)%t%dt
            return
        case (TT_CHAR)
            ! (Its length, from its declaration: a constant, or deferred.)
            d0 = syms(id)%dnode
            ok = .false.
            if (d0 > 0) then
                if (nodes(d0)%op == BASE_CHARACTER .and. nodes(d0)%a == 0) then
                    if (iand(nodes(d0)%ival, int(DECL_LEN_COLON, kind=i8)) /= 0) then
                        nodes(st)%ival = ior(nodes(st)%ival, int(DECL_LEN_COLON, kind=i8))
                        ok = .true.
                    else if (iand(nodes(d0)%ival, int(DECL_LEN_STAR, kind=i8)) == 0) then
                        if (nodes(d0)%c == 0) then
                            v = 1
                            ok = .true.
                        else
                            call const_int(nodes(d0)%c, s, v, ok)
                        end if
                        if (ok) then
                            k = new_node(N_INT, nodes(st)%line, nodes(st)%col)
                            nodes(k)%name = int_str(v)
                            nodes(k)%ival = v
                            nodes(st)%c = k
                        end if
                    end if
                end if
            end if
            if (.not. ok) then
                call fail(st, 'TYPEOF of a USE-associated CHARACTER entity of this length is not translated yet')
                return
            end if
            nodes(st)%op = BASE_CHARACTER
            return
        case default
            call fail(st, 'TYPEOF of "'//nodes(st)%name//'" is not translated yet')
            return
        end select
        k = new_node(N_INT, nodes(st)%line, nodes(st)%col)
        nodes(k)%name = int_str(int(syms(id)%t%kind, kind=i8))
        nodes(k)%ival = syms(id)%t%kind
        nodes(st)%a = k
    end subroutine typeof_used

    !> An enumeration type (F2023): a type of its own, with its enumerators as
    !> named constants of it (ordinals 1, 2, ...).
    subroutine declare_enum(st, s)
        integer, value :: st, s
        integer :: id, j, e
        if (s /= uscope_of_unit(s)) then
            call fail(st, 'an enumeration type in a BLOCK is not translated yet')
            return
        end if
        id = add_sym(nodes(st)%name, s, W_TYPE)
        syms(id)%inner = new_scope(s)
        syms(id)%enum_n = nkids(st)
        syms(id)%t%ty = TT_DERIVED
        syms(id)%t%dt = nodes(st)%name
        syms(id)%t%dts = id
        do j = 1, nkids(st)
            e = add_sym(nodes(kid(st, j))%name, s, W_PARAM)
            syms(e)%t = syms(id)%t
            syms(e)%t%ord = j
        end do
    end subroutine declare_enum

    !> Whether scope s is that of a unit (not of a BLOCK or DO CONCURRENT).
    integer function uscope_of_unit(s) result(r)
        integer, value :: s
        integer :: u
        r = -1
        do u = 1, size(uscope)
            if (uscope(u) == s) then
                r = s
                return
            end if
        end do
    end function uscope_of_unit

    !> The number of enumerators of t's type if it is an enumeration type, else 0.
    integer function enum_count(t) result(n)
        type(tinfo_t), intent(in) :: t
        n = 0
        if (t%ty /= TT_DERIVED .or. t%dts == 0) return
        n = syms(t%dts)%enum_n
    end function enum_count

    !> The instance of parameterized type g (a W_TYPE symbol) that
    !> declaration st asks for (TYPE(t(...)), or TYPE(t) with every parameter
    !> defaulted), declared if new: a type in g's scope named after the
    !> values, whose components are declared with the parameters as named
    !> constants (in a scope of their own, tpscope). 0 when it cannot be.
    recursive integer function instance(g, st, s) result(id)
        integer, value :: g, st, s
        integer :: n, pl, j, k, a, npos, ps, cs, c, d, i
        integer(i8), allocatable :: vals(:)
        logical, allocatable :: given(:)
        integer(i8) :: v
        logical :: ok
        character(:), allocatable :: key
        id = 0
        n = syms(g)%pnode
        pl = nodes(n)%b
        allocate (vals(nkids(pl)), given(nkids(pl)))
        given = .false.
        vals = 0
        if (nodes(st)%d /= 0) then
            npos = 0
            do j = 1, nkids(nodes(st)%d)
                a = kid(nodes(st)%d, j)
                k = 0
                if (nodes(a)%kind == N_KWARG) then
                    do i = 1, nkids(pl)
                        if (nodes(kid(pl, i))%name == nodes(a)%name) k = i
                    end do
                    a = nodes(a)%a
                else
                    npos = npos + 1
                    k = npos
                end if
                if (k == 0 .or. k > nkids(pl)) return
                call const_int(a, s, v, ok)
                if (.not. ok) then
                    call fail(a, 'a type parameter that is not a known constant is not translated yet')
                    return
                end if
                vals(k) = v
                given(k) = .true.
            end do
        end if
        ! The parameters as named constants, in order (defaults may use
        ! earlier ones).
        ps = new_scope(syms(g)%inner)
        key = nodes(n)%name
        do k = 1, nkids(pl)
            if (.not. given(k)) then
                a = 0
                d = param_decl(n, nodes(kid(pl, k))%name)
                if (d /= 0) then
                    do i = 1, nkids(d)
                        if (nodes(kid(d, i))%name == nodes(kid(pl, k))%name) a = nodes(kid(d, i))%a
                    end do
                end if
                if (a == 0) return
                call const_int(a, ps, v, ok)
                if (.not. ok) then
                    call fail(a, 'a type parameter that is not a known constant is not translated yet')
                    return
                end if
                vals(k) = v
            end if
            i = add_sym(nodes(kid(pl, k))%name, ps, W_PARAM)
            syms(i)%t%ty = TT_INT
            syms(i)%t%kind = 4
            syms(i)%known = .true.
            syms(i)%value = vals(k)
            if (vals(k) < 0) then
                key = key//'_m'//int_str(-vals(k))
            else
                key = key//'_'//int_str(vals(k))
            end if
        end do
        decl_inst(st) = 0
        do i = 1, ninst
            if (insts(i)%node == n .and. insts(i)%key == key) then
                decl_inst(st) = i
                id = find_in(key, syms(g)%inner)
                return
            end if
        end do
        ! A new instance.
        id = add_sym(key, syms(g)%inner, W_TYPE)
        syms(id)%t%ty = TT_DERIVED
        syms(id)%t%dt = key
        syms(id)%t%dts = id
        syms(id)%tpscope = ps
        cs = new_scope(ps)
        syms(id)%inner = cs
        do j = 1, nkids(n)
            c = kid(n, j)
            if (nodes(c)%kind /= N_DECL) cycle
            if (iand(nodes(c)%ival, int(DECL_KIND + DECL_LEN, kind=i8)) /= 0) cycle
            call declare(c, cs)
        end do
        if (ninst == size(insts)) call grow_insts()
        ninst = ninst + 1
        insts(ninst)%node = n
        insts(ninst)%key = key
        insts(ninst)%vals = vals
        decl_inst(st) = ninst
    contains
        subroutine grow_insts()
            type(inst_t), allocatable :: tmp(:)
            allocate (tmp(2*ninst))
            tmp(1:ninst) = insts(1:ninst)
            call move_alloc(tmp, insts)
        end subroutine grow_insts
    end function instance

    !> The N_DECL declaring type parameter name in TYPE definition n, or 0.
    integer function param_decl(n, name) result(d)
        integer, value :: n
        character(*), intent(in) :: name
        integer :: j, k
        do j = 1, nkids(n)
            d = kid(n, j)
            if (nodes(d)%kind /= N_DECL) cycle
            if (iand(nodes(d)%ival, int(DECL_KIND + DECL_LEN, kind=i8)) == 0) cycle
            do k = 1, nkids(d)
                if (nodes(kid(d, k))%name == name) return
            end do
        end do
        d = 0
    end function param_decl

    !> EXTERNAL procedures: functions when typed, otherwise of unknown kind
    !> (callable, and passable as arguments).
    recursive subroutine declare_external(st, s)
        integer, value :: st, s
        integer :: j, id
        type(tinfo_t) :: t
        if (nodes(st)%op /= BASE_IMPLICIT .and. nodes(st)%op /= 0) then
            call base_type(nodes(st)%op, nodes(st)%a, s, st, t)
            if (t%ty == TT_NONE) return
        end if
        do j = 1, nkids(st)
            id = find_in(nodes(kid(st, j))%name, s)
            if (id == 0) id = add_sym(nodes(kid(st, j))%name, s, W_EXT)
            if (t%ty /= TT_NONE) then
                syms(id)%what = W_FUNC
                syms(id)%t = t
            else if (syms(id)%what == W_VAR) then
                ! (Typed before: a function.)
                syms(id)%what = W_FUNC
            else if (implicit_on(s) .and. file_function(nodes(kid(st, j))%name)) then
                ! (A function of the file, only passed as an argument here: of
                ! its implicit type, declared in the output, so that the
                ! compiler knows it is a function.)
                syms(id)%what = W_FUNC
                syms(id)%t = implicit_tinfo(nodes(kid(st, j))%name, s)
                call record_implicit(id)
            else
                syms(id)%what = W_EXT
            end if
        end do
    end subroutine declare_external

    !> The dummies of procedure u declared EXTERNAL without a type and not
    !> called in u, only passed on (QAGI1's F, given to QAGIE1, which calls
    !> F(X, PHI)): a function, of the type the procedure they reach gives
    !> it, when that one calls it as a function (procedure_kind). The output
    !> then declares their type, since under IMPLICIT NONE an EXTERNAL
    !> without one is a subroutine, and gfortran rejects a function passed
    !> for it when it sees both units.
    subroutine typed_external_dummies(u)
        integer, value :: u
        integer :: j, d, id
        type(tinfo_t) :: t
        if (nodes(u)%kind /= N_FUNCTION .or. nodes(u)%a <= 0) return
        if (proc_scope(u) == 0) return
        if (.not. implicit_on(proc_scope(u))) return
        do j = 1, nkids(nodes(u)%a)
            d = kid(nodes(u)%a, j)
            if (nodes(d)%kind /= N_NAME) cycle
            id = find_in(nodes(d)%name, proc_scope(u))
            if (id == 0) cycle
            if (syms(id)%what /= W_EXT) cycle
            if (procedure_kind(u, nodes(d)%name, 0, t) /= 1) cycle
            syms(id)%what = W_FUNC
            syms(id)%t = t
            call record_implicit(id)
        end do
    end subroutine typed_external_dummies

    !> What procedure unit g does with its dummy procedure nm: 1 if it is a
    !> function (t its type: declared, or implicit in g), 2 if a subroutine,
    !> 0 if unknown. Found from g's declarations, its calls of nm, or else
    !> the procedures of the file g passes nm to (up to depth 8).
    recursive integer function procedure_kind(g, nm, depth, t) result(k)
        integer, value :: g, depth
        character(*), intent(in) :: nm
        type(tinfo_t), intent(out) :: t
        integer :: id, q
        k = 0
        t = tinfo_t()
        if (g <= 0 .or. depth > 8) return
        if (proc_scope(g) == 0) return
        id = find_in(nm, proc_scope(g))
        if (id > 0) then
            if (syms(id)%what == W_FUNC .and. syms(id)%t%ty /= TT_NONE) then
                k = 1
                t = syms(id)%t
                return
            else if (syms(id)%what == W_SUB) then
                k = 2
                return
            end if
        end if
        do q = 1, nkids(g)
            if (nodes(kid(g, q))%kind == N_CONTAINS) exit
            k = scan(kid(g, q))
            if (k /= 0) return
        end do
    contains
        recursive integer function scan(n) result(r)
            integer, value :: n
            integer :: j, h, f, a
            r = 0
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_CALL_STMT)
                if (nodes(n)%name == nm) then
                    r = 2
                    return
                end if
            case (N_CALL)
                if (nodes(n)%name == nm) then
                    r = 1
                    if (id > 0) t = syms(id)%t
                    if (t%ty == TT_NONE) t = implicit_tinfo(nm, proc_scope(g))
                    return
                end if
            end select
            if (nodes(n)%kind == N_CALL_STMT .or. nodes(n)%kind == N_CALL) then
                ! (nm passed on, by position, to a procedure of the file.)
                do j = 1, nkids(n)
                    a = kid(n, j)
                    if (nodes(a)%kind == N_KWARG) exit
                    if (nodes(a)%kind /= N_NAME) cycle
                    if (nodes(a)%name /= nm) cycle
                    h = find_in(nodes(n)%name, 1)
                    if (h == 0) exit
                    f = syms(h)%pnode
                    if (f <= 0) exit
                    if (nodes(f)%a <= 0) exit
                    if (j > nkids(nodes(f)%a)) exit
                    r = procedure_kind(f, nodes(kid(nodes(f)%a, j))%name, depth + 1, t)
                    if (r /= 0) return
                end do
            end if
            r = scan(nodes(n)%a)
            if (r == 0) r = scan(nodes(n)%b)
            if (r == 0) r = scan(nodes(n)%c)
            if (r == 0) r = scan(nodes(n)%d)
            if (r /= 0) return
            do j = 1, nkids(n)
                r = scan(kid(n, j))
                if (r /= 0) return
            end do
        end function scan
    end function procedure_kind

    !> Whether name is a dummy argument of the procedure being typed.
    logical function unit_dummy(name) result(yes)
        character(*), intent(in) :: name
        integer :: k, args
        yes = .false.
        if (cur_top <= 0) return
        if (nodes(cur_top)%kind /= N_FUNCTION) return
        args = nodes(cur_top)%a
        if (args <= 0) return
        do k = 1, nkids(args)
            if (allocated(nodes(kid(args, k))%name)) then
                if (nodes(kid(args, k))%name == name) yes = .true.
            end if
        end do
    end function unit_dummy

    !> Whether the file defines an external function named name.
    logical function file_function(name) result(yes)
        character(*), intent(in) :: name
        integer :: i, u
        yes = .false.
        if (file_root == 0) return
        do i = 1, nkids(file_root)
            u = kid(file_root, i)
            if (nodes(u)%kind /= N_FUNCTION) cycle
            if (nodes(u)%name == name .and. nodes(u)%op /= 1) yes = .true.
        end do
    end function file_function

    !> The Fortran backend: derived-type definition st as a symbol of scope s,
    !> with its components (the parent's first, for an extended type); a
    !> parameterized type's instances are declared as they are used.
    recursive subroutine declare_type(st, s)
        integer, value :: st, s
        integer :: id, cs, j, c, p, k, n, j2, k2, id2
        type(tinfo_t) :: tb
        id = add_sym(nodes(st)%name, s, W_TYPE)
        syms(id)%pnode = st
        syms(id)%t%ty = TT_DERIVED
        syms(id)%t%dt = nodes(st)%name
        syms(id)%t%dts = id
        if (nodes(st)%b /= 0) then
            ! A parameterized type: its instances are declared as they are used.
            syms(id)%pdt = .true.
            syms(id)%inner = s
            return
        end if
        ! (Components are found in cs alone; types and kinds in their
        ! declarations are those of s.)
        cs = new_scope(s)
        syms(id)%inner = cs
        syms(id)%t%ty = TT_DERIVED
        syms(id)%t%dt = nodes(st)%name
        syms(id)%t%dts = id
        if (nodes(st)%a /= 0) then
            ! EXTENDS: the parent's components first.
            p = lookup(nodes(nodes(st)%a)%name, s)
            if (p == 0) then
                call fail(st, 'the parent type is not known here')
                return
            end if
            do k = 1, nsym
                if (syms(k)%scope /= syms(p)%inner) cycle
                n = add_sym(syms(k)%name, cs, W_VAR)
                syms(n) = syms(k)
                syms(n)%scope = cs
            end do
            ! (The parent component, named after the parent type.)
            n = add_sym(nodes(nodes(st)%a)%name, cs, W_VAR)
            syms(n)%t%ty = TT_DERIVED
            syms(n)%t%dt = nodes(nodes(st)%a)%name
            syms(n)%t%dts = syms(p)%t%dts
        end if
        do j = 1, nkids(st)
            c = kid(st, j)
            select case (nodes(c)%kind)
            case (N_DECL)
                if (nodes(c)%op == BASE_PROCEDURE) then
                    call fail(c, 'procedure pointer components are not translated yet')
                    cycle
                end if
                ! (The type parameters of an instance are not components.)
                if (iand(nodes(c)%ival, int(DECL_KIND + DECL_LEN, kind=i8)) /= 0) cycle
                if (iand(nodes(c)%ival, int(DECL_PARAMETER, kind=i8)) /= 0) then
                    call fail(c, 'type parameters are not translated yet')
                    cycle
                end if
                call declare(c, cs)
                ! (A BOZ default value takes the component's type.)
                do j2 = 1, nkids(c)
                    k2 = kid(c, j2)
                    if (nodes(k2)%a == 0 .or. nodes(k2)%ival /= 0) cycle
                    if (nodes(nodes(k2)%a)%kind /= N_BOZ) cycle
                    tb = type_expr(nodes(k2)%a)
                    id2 = find_in(nodes(k2)%name, cs)
                    if (id2 > 0) call mark_boz(nodes(k2)%a, syms(id2)%t)
                end do
            case default
                call fail(c, 'type-bound procedures are not translated yet')
            end select
        end do
    end subroutine declare_type

    ! ------------------------------------------------------------------ bodies
    !> The Fortran backend: type the statements of program unit u (top: the
    !> outermost unit containing it), its specification part, then its
    !> executable statements, then its internal procedures.
    recursive subroutine type_unit_body(u, top)
        integer, value :: u, top
        integer :: j, c, k, save_scope
        logical :: started
        cur_top = top
        save_scope = cur_scope
        cur_scope = proc_scope(u)
        if (u == top) nlabels = 0
        call typed_external_dummies(u)
        do j = 1, nkids(u)
            c = kid(u, j)
            if (nodes(c)%kind /= N_USE .or. nodes(c)%c /= 1) cycle
            if (find_in(nodes(c)%name, cur_scope) /= 0) cycle
            call use_module(c, cur_scope)
        end do
        started = .false.
        do j = 1, nkids(u)
            c = kid(u, j)
            if (nodes(c)%kind == N_CONTAINS) then
                do k = 1, nkids(c)
                    call type_internal(kid(c, k), top)
                end do
                cur_scope = proc_scope(u)
            else
                ! (A statement function ends the declarations; it is written
                ! as it is.)
                if (.not. started) then
                    if (stmt_function(c)) cycle
                    started = .not. spec_stmt(c)
                    if (started) call shadow_externals(u)
                end if
                call type_stmt(c)
            end if
        end do
        cur_scope = save_scope
    contains
        !> A name unit u assigns to (or a DO variable), or passes as an
        !> actual argument, that it does not declare is a variable of the
        !> unit even where an external procedure of the file has that name
        !> (only EXTERNAL makes it the procedure), as the compiler takes it
        !> (shadow_externals there): a variable of its implicit type.
        subroutine shadow_externals(u)
            integer, value :: u
            integer :: q
            if (.not. implicit_on(cur_scope)) return
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind == N_CONTAINS) exit
                call walk(kid(u, q))
            end do
        end subroutine shadow_externals

        recursive subroutine walk(n)
            integer, value :: n
            integer :: q
            if (n <= 0) return
            select case (nodes(n)%kind)
            case (N_ASSIGN, N_DO)
                call local(nodes(n)%a)
            case (N_CALL_STMT, N_CALL)
                do q = 1, nkids(n)
                    call local(kid(n, q))
                end do
            case (N_FUNCTION)
                return
            end select
            do q = 1, nkids(n)
                call walk(kid(n, q))
            end do
        end subroutine walk

        subroutine local(t)
            integer, value :: t
            integer :: id
            if (t <= 0) return
            if (nodes(t)%kind /= N_NAME) return
            if (find_in(nodes(t)%name, cur_scope) /= 0) return
            id = lookup(nodes(t)%name, cur_scope)
            if (id == 0) return
            if (syms(id)%scope /= 1) return
            if (syms(id)%what /= W_FUNC .and. syms(id)%what /= W_SUB .and. syms(id)%what /= W_EXT) return
            id = add_implicit(nodes(t)%name, cur_scope, W_VAR)
        end subroutine local

        logical function spec_stmt(st)
            integer, value :: st
            select case (nodes(st)%kind)
            case (N_USE, N_IMPLICIT_NONE, N_DECL, N_TYPEDEF, N_ACCESS, N_INTERFACE, N_ENUM_TYPE, N_DATA, N_NAMELIST, &
                  N_EQUIV, N_COMMON, N_ATTR)
                spec_stmt = .true.
            case default
                spec_stmt = .false.
            end select
        end function spec_stmt

        !> Whether st defines a statement function, f(x, y) = expr, f not an
        !> array: f becomes a function of its type, and the dummies are
        !> variables of the unit (declared in the output if typed implicitly).
        logical function stmt_function(st) result(yes)
            integer, value :: st
            integer :: t, q, id, d
            type(tinfo_t) :: tv
            yes = .false.
            if (nodes(st)%kind /= N_ASSIGN) return
            t = nodes(st)%a
            if (nodes(t)%kind /= N_CALL) return
            do q = 1, nkids(t)
                if (nodes(kid(t, q))%kind /= N_NAME) return
            end do
            id = find_in(nodes(t)%name, cur_scope)
            if (id > 0) then
                if (syms(id)%what /= W_VAR .or. syms(id)%t%rank /= 0) return
            else
                if (.not. implicit_on(cur_scope)) return
                id = add_implicit(nodes(t)%name, cur_scope, W_VAR)
            end if
            syms(id)%what = W_FUNC
            syms(id)%stmt_fn = .true.
            do q = 1, nkids(t)
                d = lookup(nodes(kid(t, q))%name, cur_scope)
                if (d == 0 .and. implicit_on(cur_scope)) d = add_implicit(nodes(kid(t, q))%name, cur_scope, W_VAR)
            end do
            tv = type_expr(nodes(st)%b)
            ! (The definition, so marked for the backend: stmt_fn_def.)
            ann(t)%callee = CALLEE_STMT_FN
            yes = .true.
        end function stmt_function
    end subroutine type_unit_body

    recursive subroutine type_internal(f, top)
        integer, value :: f, top
        integer :: saved(64), n0, i
        ! (An internal procedure has labels of its own.)
        n0 = min(nlabels, 64)
        saved(1:n0) = labels(1:n0)
        nlabels = 0
        call type_unit_body(f, top)
        nlabels = n0
        do i = 1, n0
            labels(i) = saved(i)
        end do
    end subroutine type_internal

    !> The Fortran backend: the types of the expressions of statement st,
    !> recursing into the blocks of constructs; a statement the backend cannot
    !> translate marks its unit as not translatable.
    recursive subroutine type_stmt(st)
        integer, value :: st
        integer :: j, k, arm, id
        type(tinfo_t) :: ta
        type(tinfo_t) :: t
        logical :: enum_sel
        if (nodes(st)%label /= 0) call note_label(st)
        select case (nodes(st)%kind)
        case (N_USE, N_ACCESS)
            ! (A parameterized type named here stands for its instances.)
            do j = 1, nkids(st)
                k = lookup(nodes(kid(st, j))%name, cur_scope)
                ! (A name in a PUBLIC or PRIVATE statement that the module
                ! declares nowhere else: with implicit typing, a variable.)
                if (k == 0 .and. nodes(st)%kind == N_ACCESS .and. implicit_on(cur_scope) .and. &
                    index(nodes(kid(st, j))%name, '(') == 0) &
                    k = add_implicit(nodes(kid(st, j))%name, cur_scope, W_VAR)
                if (k == 0) cycle
                if (syms(k)%what /= W_TYPE) cycle
                if (.not. syms(syms(k)%t%dts)%pdt) cycle
                if (nodes(st)%kind == N_USE .and. nodes(kid(st, j))%a /= 0) then
                    call fail(kid(st, j), 'renaming a parameterized type is not translated yet')
                    cycle
                end if
                pdt_ref(kid(st, j)) = syms(syms(k)%t%dts)%pnode
            end do
        case (N_IMPLICIT_NONE, N_TYPEDEF, N_CONTINUE, N_RETURN, N_EXIT, N_CYCLE, N_ENUM_TYPE, N_ATTR)
        case (N_DECL)
            do j = 1, nkids(st)
                k = kid(st, j)
                if (nodes(k)%a /= 0 .and. nodes(k)%ival == 0) then
                    t = type_expr(nodes(k)%a)
                    id = lookup(nodes(k)%name, cur_scope)
                    if (id > 0) call mark_boz(nodes(k)%a, syms(id)%t)
                end if
                if (nodes(k)%b /= 0) call type_shape(nodes(k)%b)
            end do
            if (nodes(st)%b /= 0) call type_shape(nodes(st)%b)
            if (nodes(st)%c /= 0) t = type_expr(nodes(st)%c)
        case (N_ASSIGN)
            hoist_ok = no_hoist == 0
            t = type_expr(nodes(st)%a)
            ta = type_expr(nodes(st)%b)
            call mark_boz(nodes(st)%b, t)
            hoist_ok = .false.
            call constructor_moves(st)
        case (N_IF, N_WHERE)
            if (nodes(st)%kind == N_WHERE) no_hoist = no_hoist + 1
            do j = 1, nkids(st)
                arm = kid(st, j)
                if (nodes(arm)%a /= 0) t = type_expr(nodes(arm)%a)
                call type_block(arm)
            end do
            if (nodes(st)%kind == N_WHERE) no_hoist = no_hoist - 1
        case (N_DO)
            t = type_expr(nodes(st)%a)
            t = type_expr(nodes(st)%b)
            t = type_expr(nodes(st)%c)
            if (nodes(st)%d /= 0) t = type_expr(nodes(st)%d)
            block
                integer :: was
                was = len(active_do)
                if (nodes(nodes(st)%a)%kind == N_NAME) active_do = active_do//nodes(nodes(st)%a)%name//'|'
                call type_block(st)
                active_do = active_do(1:was)
            end block
        case (N_DO_WHILE)
            t = type_expr(nodes(st)%a)
            call type_block(st)
        case (N_DO_FOREVER)
            call type_block(st)
        case (N_STOP)
            if (nodes(st)%a /= 0) t = type_expr(nodes(st)%a)
            if (nodes(st)%b /= 0) t = type_expr(nodes(st)%b)
        case (N_NAMELIST)
            continue
        case (N_PRINT, N_READ)
            if (nodes(st)%a /= 0) then
                if (.not. is_namelist_ref(nodes(st)%a) .and. nodes(nodes(st)%a)%kind /= N_STR) &
                    t = type_expr(nodes(st)%a)
            end if
            if (nodes(st)%b /= 0) t = type_expr(nodes(st)%b)
            if (nodes(st)%c /= 0) t = type_expr(nodes(st)%c)
            if (nodes(st)%d /= 0) t = type_expr(nodes(st)%d)
            if (nodes(st)%op /= 0) t = type_expr(nodes(st)%op)
            if (nodes(st)%kind == N_READ .and. nodes(st)%ival /= 0) t = type_expr(int(nodes(st)%ival))
            hoist_ok = nodes(st)%kind == N_PRINT
            do j = 1, nkids(st)
                t = type_expr(kid(st, j))
            end do
            hoist_ok = .false.
            if (nodes(st)%kind == N_PRINT) call check_at_format(st)
            if (nodes(st)%modes /= 0) then
                do j = 1, nkids(nodes(st)%modes)
                    k = kid(nodes(st)%modes, j)
                    t = type_expr(nodes(k)%a)
                    if (nodes(k)%name == 'leading_zero') &
                        call fail(k, 'LEADING_ZERO= is not translated yet (gfortran lacks it)')
                end do
            end if
        case (N_CALL_STMT)
            if (nodes(st)%a /= 0) then
                call fail(st, 'calls of type-bound procedures are not translated yet')
                return
            end if
            k = lookup(nodes(st)%name, cur_scope)
            if (k == 0) then
                ! (gfortran's extensions with a standard equivalent: that
                ! equivalent, which may be another statement.)
                call gnu_standard_form(st)
                if (nodes(st)%kind /= N_CALL_STMT) then
                    call type_stmt(st)
                    return
                end if
            end if
            if (k == 0 .and. unit_dummy(nodes(st)%name)) then
                ! (A dummy only called, without EXTERNAL: a dummy subroutine,
                ! as FORTRAN 77 has it.)
                k = add_sym(nodes(st)%name, cur_scope, W_EXT)
            end if
            if (k == 0 .and. typing_undefined .and. .not. intrinsic_subroutine(nodes(st)%name)) then
                ! (A subroutine the program using the code supplies.)
                k = add_sym(nodes(st)%name, cur_scope, W_EXT)
            end if
            if (k > 0) then
                if (syms(k)%what /= W_SUB .and. syms(k)%what /= W_EXT .and. syms(k)%what /= W_GENERIC) &
                    call fail(st, '"'//nodes(st)%name//'" is not a subroutine here')
            else if (.not. intrinsic_subroutine(nodes(st)%name)) then
                call fail(st, 'subroutine "'//nodes(st)%name//'" is not known here')
            else if (nodes(st)%name == 'tokenize') then
                ann(st)%helper = .true.
            end if
            hoist_ok = .true.
            do j = 1, nkids(st)
                t = type_expr(kid(st, j))
                call check_nil_arg(st, j)
            end do
            hoist_ok = .false.
            call note_call(st)
            ! A generic subroutine: the specific its arguments select.
            if (k > 0) then
                if (syms(k)%what == W_GENERIC) call call_specific(st, k)
                if (syms(k)%what == W_SUB .and. syms(k)%scope /= 1) ann(st)%proc = interface_node(syms(k)%pnode)
            end if
        case (N_SELECT)
            t = type_expr(nodes(st)%a)
            enum_sel = enum_count(t) > 0
            do j = 1, nkids(st)
                arm = kid(st, j)
                if (nodes(arm)%a /= 0) then
                    do k = 1, nkids(nodes(arm)%a)
                        t = type_expr(kid(nodes(arm)%a, k))
                        ! (Enumerations are selected by ordinal, so each value
                        ! must be an enumerator.)
                        if (enum_sel) call check_enum_case(kid(nodes(arm)%a, k))
                    end do
                end if
                call type_block(arm)
            end do
        case (N_ALLOCATE, N_DEALLOCATE)
            if (nodes(st)%op /= 0) then
                ! ALLOCATE (type :: objects): an intrinsic type, or a derived one.
                if (nodes(st)%op /= BASE_DERIVED) then
                    call base_type(nodes(st)%op, nodes(st)%a, cur_scope, st, t)
                    if (nodes(st)%b /= 0) t = type_expr(nodes(st)%b)
                else if (lookup(nodes(st)%name, cur_scope) == 0) then
                    call fail(st, 'type "'//nodes(st)%name//'" is not known here')
                end if
            else if (len(nodes(st)%name) > 0) then
                if (lookup(nodes(st)%name, cur_scope) == 0) &
                    call fail(st, 'type "'//nodes(st)%name//'" is not known here')
            end if
            do j = 1, nkids(st)
                t = type_expr(kid(st, j))
            end do
        case (N_GOTO)
            if (nodes(st)%op == 1) t = type_expr(nodes(st)%a)
        case (N_ARITH_IF)
            ! (Written as a BLOCK with the value in a temporary.)
            t = type_expr(nodes(st)%a)
            if (t%ty /= TT_INT .and. t%ty /= TT_REAL) call fail(st, 'arithmetic IF of this type is not translated yet')
            ann(st) = t
        case (N_IOCTL, N_NULLIFY)
            do j = 1, nkids(st)
                t = type_expr(kid(st, j))
                if (nodes(st)%kind == N_IOCTL .and. nodes(kid(st, j))%name == 'leading_zero') &
                    call fail(kid(st, j), 'LEADING_ZERO= is not translated yet (gfortran lacks it)')
            end do
        case (N_PTR_ASSIGN)
            t = type_expr(nodes(st)%a)
            t = type_expr(nodes(st)%b)
        case (N_INTERFACE)
        case (N_COMMON)
            ! (Typed for the backend, which may declare a block's objects in
            ! a module.)
            do j = 1, nkids(st)
                do k = 1, nkids(kid(st, j))
                    t = type_expr(kid(kid(st, j), k))
                end do
            end do
        case (N_EQUIV)
            ! (Typed for the backend, which may write a group as ASSOCIATE.)
            do j = 1, nkids(st)
                do k = 1, nkids(kid(st, j))
                    t = type_expr(kid(kid(st, j), k))
                end do
            end do
        case (N_DATA)
            do j = 1, nkids(st)
                arm = kid(st, j)
                do k = 1, nkids(nodes(arm)%a)
                    t = type_expr(kid(nodes(arm)%a, k))
                end do
                do k = 1, nkids(nodes(arm)%b)
                    if (nodes(kid(nodes(arm)%b, k))%kind == N_KWARG) then
                        t = type_expr(nodes(kid(nodes(arm)%b, k))%a)
                        t = type_expr(nodes(kid(nodes(arm)%b, k))%b)
                    else
                        t = type_expr(kid(nodes(arm)%b, k))
                    end if
                end do
            end do
        case (N_BLOCK)
            if (nodes(st)%ival == 2) then
                call fail(st, 'coarrays (CRITICAL) are not translated yet')
                return
            end if
            call type_construct_block(st)
        case (N_DO_CONCURRENT, N_FORALL)
            if (nodes(st)%kind == N_FORALL) no_hoist = no_hoist + 1
            call type_concurrent(st)
            if (nodes(st)%kind == N_FORALL) no_hoist = no_hoist - 1
        case default
            call fail(st, construct_name(nodes(st)%kind)//' is not translated yet')
        end select
    end subroutine type_stmt

    !> `BLOCK`: a scope of its own.
    recursive subroutine type_construct_block(st)
        integer, value :: st
        integer :: s, saved
        saved = cur_scope
        s = new_scope(cur_scope)
        cur_scope = s
        call declare_spec(st, s)
        call type_block(st)
        cur_scope = saved
    end subroutine type_construct_block

    !> DO CONCURRENT or FORALL: its indices are INTEGER variables of the
    !> construct (of the header's kind, or else of the variable of that name
    !> outside).
    recursive subroutine type_concurrent(st)
        integer, value :: st
        integer :: s, saved, h, j, sp, id, outer
        integer(i8) :: k
        logical :: ok
        type(tinfo_t) :: t
        saved = cur_scope
        h = nodes(st)%a
        do j = 1, nkids(h)
            sp = kid(h, j)
            t = type_expr(nodes(sp)%a)
            t = type_expr(nodes(sp)%b)
            if (nodes(sp)%c /= 0) t = type_expr(nodes(sp)%c)
        end do
        s = new_scope(cur_scope)
        do j = 1, nkids(h)
            sp = kid(h, j)
            id = add_sym(nodes(sp)%name, s, W_VAR)
            syms(id)%t%ty = TT_INT
            syms(id)%t%kind = 4
            if (nodes(h)%ival == 1 .and. nodes(h)%b /= 0) then
                call const_int(nodes(h)%b, saved, k, ok)
                if (.not. ok) call fail(h, 'a kind that is not a known constant is not translated yet')
                syms(id)%t%kind = int(k)
            else if (nodes(h)%ival /= 1) then
                outer = lookup(nodes(sp)%name, saved)
                if (outer > 0) syms(id)%t%kind = syms(outer)%t%kind
            end if
        end do
        cur_scope = s
        if (nodes(st)%b /= 0) t = type_expr(nodes(st)%b)
        if (nodes(st)%kind == N_DO_CONCURRENT .and. nodes(st)%c /= 0) then
            do j = 1, nkids(nodes(st)%c)
                t = type_expr(kid(nodes(st)%c, j))
            end do
        end if
        call type_block(st)
        cur_scope = saved
    end subroutine type_concurrent

    recursive subroutine check_enum_case(v)
        integer, value :: v
        if (nodes(v)%kind == N_RANGE) then
            if (nodes(v)%a /= 0) call check_enum_case(nodes(v)%a)
            if (nodes(v)%b /= 0) call check_enum_case(nodes(v)%b)
            return
        end if
        if (ann(v)%ord == 0 .or. nodes(v)%kind /= N_NAME) call fail(v, 'a CASE value of an enumeration that is not an enumerator '// &
                                       'is not translated yet')
    end subroutine check_enum_case

    !> x = t(..., m, ...), with m an ALLOCATABLE variable for an ALLOCATABLE
    !> component: m is assigned after the constructor, if allocated (see
    !> moved). Only for a scalar target the constructor does not refer to,
    !> and a type that extends none.
    subroutine constructor_moves(st)
        integer, value :: st
        integer :: c, ty, j, k, npos, comp, v, i
        character(:), allocatable :: tname
        logical :: any_moved
        c = nodes(st)%b
        if (nodes(c)%kind /= N_CALL) return
        ty = lookup(nodes(c)%name, cur_scope)
        if (ty == 0) return
        if (syms(ty)%what /= W_TYPE .or. syms(ty)%enum_n > 0) return
        ! (Not for a type that extends another: its positional arguments
        ! start with the parent's components.)
        if (syms(ty)%pnode == 0) return
        if (nodes(syms(ty)%pnode)%a /= 0) return
        if (ann(nodes(st)%a)%rank /= 0) return
        any_moved = .false.
        npos = 0
        do j = 1, nkids(c)
            k = kid(c, j)
            comp = 0
            if (nodes(k)%kind == N_KWARG) then
                comp = find_in(nodes(k)%name, syms(ty)%inner)
                v = nodes(k)%a
            else
                npos = npos + 1
                comp = nth_component(syms(ty)%inner, npos)
                v = k
            end if
            if (comp == 0) return
            if (.not. syms(comp)%alloc .or. nodes(v)%kind /= N_NAME) cycle
            i = lookup(nodes(v)%name, cur_scope)
            if (i == 0) cycle
            if (.not. syms(i)%alloc) cycle
            moved(k) = .true.
            any_moved = .true.
        end do
        if (.not. any_moved) return
        tname = base_name(nodes(st)%a)
        do j = 1, nkids(c)
            if (refers_to(kid(c, j), tname)) then
                do k = 1, nkids(c)
                    moved(kid(c, k)) = .false.
                end do
                return
            end if
        end do
        ! Positional arguments get their components' names.
        npos = 0
        do j = 1, nkids(c)
            k = kid(c, j)
            if (nodes(k)%kind == N_KWARG) cycle
            npos = npos + 1
            kwname(k)%s = syms(nth_component(syms(ty)%inner, npos))%name
        end do
    contains
        integer function nth_component(cs, n) result(id)
            integer, value :: cs, n
            integer :: q, m
            m = 0
            id = 0
            do q = 1, nsym
                if (syms(q)%scope /= cs) cycle
                m = m + 1
                if (m == n) then
                    id = q
                    return
                end if
            end do
        end function nth_component
    end subroutine constructor_moves

    function base_name(e) result(nm)
        integer, value :: e
        character(:), allocatable :: nm
        integer :: x
        x = e
        do while (nodes(x)%kind == N_COMPONENT .or. nodes(x)%kind == N_SUBSTR)
            x = nodes(x)%a
        end do
        nm = nodes(x)%name
    end function base_name

    recursive logical function refers_to(e, nm) result(yes)
        integer, value :: e
        character(*), intent(in) :: nm
        integer :: j
        yes = .false.
        if (e == 0) return
        if ((nodes(e)%kind == N_NAME .or. nodes(e)%kind == N_CALL) .and. nodes(e)%name == nm) then
            yes = .true.
            return
        end if
        if (nodes(e)%kind == N_KWARG .or. nodes(e)%kind == N_UNARY .or. nodes(e)%kind == N_BINARY .or. &
            nodes(e)%kind == N_COMPONENT .or. nodes(e)%kind == N_SUBSTR .or. nodes(e)%kind == N_RANGE) then
            if (refers_to(nodes(e)%a, nm)) yes = .true.
            if (nodes(e)%kind /= N_KWARG .and. nodes(e)%kind /= N_COMPONENT) then
                if (refers_to(nodes(e)%b, nm)) yes = .true.
            end if
        end if
        do j = 1, nkids(e)
            if (refers_to(kid(e, j), nm)) yes = .true.
        end do
    end function refers_to

    !> A PRINT or WRITE with AT edit descriptors (F2023) in its constant
    !> format: translatable when every CHARACTER edit is AT (so each CHARACTER
    !> item meets one, whatever the sizes of arrays) and each item is a
    !> scalar, a whole array or an implied DO of scalars.
    subroutine check_at_format(st)
        integer, value :: st
        type(format_t) :: fmt
        character(:), allocatable :: msg
        integer :: at, j, nat
        logical :: other, ok
        character(len=32), allocatable :: texts(:)
        if (nodes(st)%a == 0) return
        if (nodes(nodes(st)%a)%kind /= N_STR) return
        if (index(lower_text(nodes(nodes(st)%a)%name), 'at') == 0) return
        call parse_format(nodes(nodes(st)%a)%name, fmt, msg, at)
        if (len(msg) > 0) return
        nat = 0
        other = .false.
        do j = 1, fmt%ne
            if (.not. allocated(fmt%e(j)%text)) cycle
            if (fmt%e(j)%text == 'AT') then
                nat = nat + 1
            else if (fmt%e(j)%letter == 'A' .or. fmt%e(j)%letter == 'G') then
                other = .true.
            end if
        end do
        if (nat == 0) return
        if (other) then
            ! AT with A or G: with scalar items only, each item's descriptor
            ! is known here.
            do j = 1, nkids(st)
                if (nodes(kid(st, j))%kind == N_IMPLIED_DO .or. ann(kid(st, j))%rank > 0) then
                    call fail(st, 'AT with A or G edit descriptors in one format, for array items, is not '// &
                              'translated yet')
                    return
                end if
            end do
            allocate (texts(nkids(st)))
            call data_edits_for(fmt, nkids(st), texts, ok)
            if (.not. ok) return
            do j = 1, nkids(st)
                if (ann(kid(st, j))%ty == TT_CHAR .and. texts(j) == 'AT') ann(kid(st, j))%at_trim = .true.
            end do
            ann(st)%at_lower = .true.
            return
        end if
        do j = 1, nkids(st)
            if (.not. at_item_ok(kid(st, j), .true.)) then
                call fail(kid(st, j), 'this output item with an AT edit descriptor is not translated yet')
                return
            end if
        end do
        ann(st)%at_lower = .true.
    contains
        recursive logical function at_item_ok(x, top) result(ok)
            integer, value :: x
            logical, intent(in) :: top
            integer :: q
            ok = .true.
            if (nodes(x)%kind == N_IMPLIED_DO) then
                do q = 1, nkids(x)
                    if (.not. at_item_ok(kid(x, q), .false.)) ok = .false.
                end do
                return
            end if
            if (ann(x)%ty == TT_DERIVED) ok = .false.
            if (ann(x)%ty == TT_CHAR .and. ann(x)%rank > 0 .and. .not. top) ok = .false.
            ! (Every CHARACTER edit is AT: each such item is trimmed.)
            if (ann(x)%ty == TT_CHAR .and. ann(x)%rank == 0) ann(x)%at_trim = .true.
        end function at_item_ok

        function lower_text(s) result(r)
            character(*), intent(in) :: s
            character(len(s)) :: r
            integer :: q
            r = s
            do q = 1, len(s)
                if (s(q:q) >= 'A' .and. s(q:q) <= 'Z') r(q:q) = achar(iachar(s(q:q)) + 32)
            end do
        end function lower_text
    end subroutine check_at_format

    !> Whether format node f names a namelist group (NML=g, or g).
    logical function is_namelist_ref(f) result(yes)
        integer, value :: f
        integer :: id
        yes = .false.
        if (nodes(f)%kind /= N_NAME) return
        if (nodes(f)%ival == 1) then
            yes = .true.
            return
        end if
        id = lookup(nodes(f)%name, cur_scope)
        if (id > 0) yes = syms(id)%what == W_NAMELIST
    end function is_namelist_ref

    !> BOZ constant x (F2023) takes type t, if INTEGER or REAL.
    recursive subroutine mark_boz(x, t)
        integer, value :: x
        type(tinfo_t), intent(in) :: t
        integer :: j
        if (x == 0) return
        if (nodes(x)%kind == N_IMPLIED_DO) then
            ! (The items of an implied DO in a typed array constructor.)
            do j = 1, nkids(x)
                call mark_boz(kid(x, j), t)
            end do
            return
        end if
        if (nodes(x)%kind /= N_BOZ) return
        if (t%ty /= TT_INT .and. t%ty /= TT_REAL) return
        ann(x)%boz_wrap = .true.
        ann(x)%ty = t%ty
        ann(x)%kind = t%kind
    end subroutine mark_boz

    !> A conditional argument with .NIL. leaves its argument out: a positional
    !> one followed by other positional arguments would need their keywords.
    subroutine check_nil_arg(st, j)
        integer, value :: st, j
        integer :: a, q, x
        logical :: nil
        a = kid(st, j)
        if (nodes(a)%kind == N_KWARG) return
        if (nodes(a)%kind /= N_COND) return
        nil = .false.
        do q = 2, nkids(a) + 1, 2
            x = kid(a, min(q, nkids(a)))
            if (nodes(x)%kind == N_NAME .and. nodes(x)%name == '$nil') nil = .true.
        end do
        if (.not. nil) return
        do q = j + 1, nkids(st)
            if (nodes(kid(st, q))%kind /= N_KWARG) &
                call fail(a, '.NIL. before other positional arguments is not translated yet')
        end do
    end subroutine check_nil_arg

    recursive subroutine type_block(b)
        integer, value :: b
        integer :: j
        do j = 1, nkids(b)
            call type_stmt(kid(b, j))
        end do
    end subroutine type_block

    recursive subroutine type_shape(sh)
        integer, value :: sh
        integer :: j, k
        type(tinfo_t) :: t
        do j = 1, nkids(sh)
            k = kid(sh, j)
            if (nodes(k)%kind == N_RANGE) then
                if (nodes(k)%a /= 0) t = type_expr(nodes(k)%a)
                if (nodes(k)%b /= 0) t = type_expr(nodes(k)%b)
            else
                t = type_expr(k)
            end if
        end do
    end subroutine type_shape

    subroutine note_label(st)
        integer, value :: st
        integer :: i
        integer, allocatable :: tmp(:)
        do i = 1, nlabels
            if (labels(i) == nodes(st)%label) then
                call fail(st, 'DO loops that share an end label are not translated yet')
                return
            end if
        end do
        if (nlabels == size(labels)) then
            allocate (tmp(2*nlabels))
            tmp(1:nlabels) = labels(1:nlabels)
            call move_alloc(tmp, labels)
        end if
        nlabels = nlabels + 1
        labels(nlabels) = nodes(st)%label
    end subroutine note_label

    function construct_name(kind) result(s)
        integer, value :: kind
        character(:), allocatable :: s
        select case (kind)
        case (N_BLOCK); s = 'BLOCK'
        case (N_ASSOCIATE); s = 'ASSOCIATE'
        case (N_SELECT_TYPE); s = 'SELECT TYPE'
        case (N_FORALL); s = 'FORALL'
        case (N_DO_CONCURRENT); s = 'DO CONCURRENT'
        case (N_SELECT_RANK); s = 'SELECT RANK'
        case (N_PTR_ASSIGN); s = 'pointer assignment'
        case (N_NULLIFY); s = 'NULLIFY'
        case (N_ARITH_IF); s = 'arithmetic IF'
        case (N_DATA); s = 'DATA'
        case (N_EQUIV); s = 'EQUIVALENCE'
        case (N_COMMON); s = 'COMMON'
        case (N_INTERFACE); s = 'an interface block'
        case (N_ENUM_TYPE); s = 'an enumeration type'
        case default; s = 'this statement'
        end select
    end function construct_name

    logical function intrinsic_subroutine(name) result(yes)
        character(*), intent(in) :: name
        select case (name)
        case ('random_number', 'random_seed', 'cpu_time', 'system_clock', 'date_and_time', 'move_alloc', &
              'get_command_argument', 'get_command', 'get_environment_variable', 'execute_command_line', &
              'mvbits', 'random_init', 'split', 'tokenize', 'srand', 'etime', 'dtime', 'second', 'ctime', &
              'fdate', 'itime', 'idate', 'ltime', 'gmtime', 'sleep', 'abort')
            yes = .true.
        case default
            yes = .false.
        end select
    end function intrinsic_subroutine

    ! ------------------------------------------------------------------ expressions
    !> The Fortran backend: the type, kind and rank of expression e (recorded
    !> for each node in ann).
    recursive function type_expr(e) result(t)
        integer, value :: e
        type(tinfo_t) :: t
        type(tinfo_t) :: ta, tb
        integer :: id, j, u
        t = tinfo_t()
        if (e == 0) return
        select case (nodes(e)%kind)
        case (N_INT)
            t%ty = TT_INT
            t%kind = literal_kind(nodes(e)%name, 4, e, TT_INT)
        case (N_REAL)
            t%ty = TT_REAL
            u = index(nodes(e)%name, '_')
            if (u == 0) u = len(nodes(e)%name) + 1
            if (scan(nodes(e)%name(1:u - 1), 'd') > 0) then
                t%kind = 8
            else
                t%kind = literal_kind(nodes(e)%name, 4, e, TT_REAL)
            end if
        case (N_LOGIC)
            t%ty = TT_LOGICAL
            t%kind = 4
            if (len(nodes(e)%name) > 0) t%kind = literal_kind('t_'//nodes(e)%name, 4, e, TT_LOGICAL)
        case (N_STR)
            t%ty = TT_CHAR
            t%kind = 1
        case (N_BOZ)
            t%ty = TT_INT
            t%kind = 4
        case (N_CPLX)
            ta = type_expr(nodes(e)%a)
            tb = type_expr(nodes(e)%b)
            t%ty = TT_COMPLEX
            t%kind = 4
            if (ta%ty == TT_REAL) t%kind = max(t%kind, ta%kind)
            if (tb%ty == TT_REAL) t%kind = max(t%kind, tb%kind)
        case (N_NAME)
            id = lookup(nodes(e)%name, cur_scope)
            if (nodes(e)%name == '$nil') then
                ! (.NIL., in a conditional argument: no value.)
                continue
            else if (id == 0) then
                if (implicit_on(cur_scope)) then
                    ! (Typed implicitly: declared in the output.)
                    id = add_implicit(nodes(e)%name, cur_scope, W_VAR)
                    t = syms(id)%t
                else
                    call fail(e, '"'//nodes(e)%name//'" is not known here')
                end if
            else if (syms(id)%what == W_VAR .or. syms(id)%what == W_PARAM) then
                t = syms(id)%t
            else if (syms(id)%what == W_FUNC .or. syms(id)%what == W_SUB .or. syms(id)%what == W_EXT) then
                ! A procedure as an actual argument.
                t%ty = TT_PROC
            else
                call fail(e, '"'//nodes(e)%name//'" is not a variable here')
            end if
        case (N_UNARY)
            ta = type_expr(nodes(e)%a)
            if (ta%ty == TT_DERIVED .or. nodes(e)%op == OP_DEFINED) then
                t = generic_operator(e, ta, ta, 1)
            else if (.not. defined_intrinsic_op(e, ta, ta, 1, t)) then
                t = ta
            end if
        case (N_BINARY)
            ta = type_expr(nodes(e)%a)
            tb = type_expr(nodes(e)%b)
            if (ta%ty == TT_NONE .or. tb%ty == TT_NONE) return
            if (enum_count(ta) > 0 .and. ta%dts == tb%dts .and. nodes(e)%op >= OP_EQ .and. nodes(e)%op <= OP_GE) then
                ! Enumerations compare by ordinal.
                t%ty = TT_LOGICAL
                t%kind = 4
                t%rank = max(ta%rank, tb%rank)
                call store_ann(e, t)
                return
            end if
            if (ta%ty == TT_DERIVED .or. tb%ty == TT_DERIVED .or. nodes(e)%op == OP_DEFINED) then
                t = generic_operator(e, ta, tb, 2)
                call store_ann(e, t)
                return
            end if
            if (defined_intrinsic_op(e, ta, tb, 2, t)) then
                call store_ann(e, t)
                return
            end if
            select case (nodes(e)%op)
            case (OP_ADD, OP_SUB, OP_MUL, OP_DIV, OP_POW)
                t = promote(ta, tb)
            case (OP_EQ, OP_NE, OP_LT, OP_LE, OP_GT, OP_GE)
                t%ty = TT_LOGICAL
                t%kind = 4
            case (OP_AND, OP_OR, OP_EQV, OP_NEQV)
                ! (Of the larger kind of the operands.)
                t%ty = TT_LOGICAL
                t%kind = max(ta%kind, tb%kind)
            case (OP_CONCAT)
                t%ty = TT_CHAR
                t%kind = 1
            end select
            t%rank = max(ta%rank, tb%rank)
        case (N_CALL)
            t = type_call(e)
        case (N_KWARG)
            t = type_expr(nodes(e)%a)
        case (N_RANGE)
            if (nodes(e)%a /= 0) ta = type_expr(nodes(e)%a)
            if (nodes(e)%b /= 0) ta = type_expr(nodes(e)%b)
            if (nodes(e)%c /= 0) ta = type_expr(nodes(e)%c)
        case (N_SUBSTR)
            t = type_expr(nodes(e)%a)
            ta = type_expr(nodes(e)%b)
        case (N_ARRAY_CONS)
            if (nodes(e)%op /= 0) then
                if (nodes(e)%op == BASE_DERIVED) then
                    id = lookup(nodes(e)%name, cur_scope)
                    if (id == 0) then
                        call fail(e, 'type "'//nodes(e)%name//'" is not known here')
                    else
                        t = syms(id)%t
                    end if
                else
                    call base_type(nodes(e)%op, nodes(e)%a, cur_scope, e, t)
                end if
                if (nodes(e)%b /= 0) ta = type_expr(nodes(e)%b)
            end if
            do j = 1, nkids(e)
                ta = type_expr(kid(e, j))
                if (nodes(e)%op /= 0) call mark_boz(kid(e, j), t)
                if (j == 1 .and. nodes(e)%op == 0) then
                    t = ta
                    if (nodes(kid(e, j))%kind == N_IMPLIED_DO) t = ann(kid(e, j))
                end if
            end do
            if (nkids(e) == 0 .and. nodes(e)%op == 0) call fail(e, 'an empty array constructor needs a type')
            t%rank = 1
        case (N_IMPLIED_DO)
            implied_depth = implied_depth + 1
            ta = type_expr(nodes(e)%a)
            ta = type_expr(nodes(e)%b)
            ta = type_expr(nodes(e)%c)
            if (nodes(e)%d /= 0) ta = type_expr(nodes(e)%d)
            do j = 1, nkids(e)
                ta = type_expr(kid(e, j))
                if (j == 1) t = ta
            end do
            implied_depth = implied_depth - 1
            ! (Its items' type; as an I/O item or a constructor item, rank 0.)
            t%rank = 0
        case (N_COMPONENT)
            t = type_component(e)
        case (N_MULTI)
            ! (A subscript; its count is set by count_multi.)
            ta = type_expr(nodes(e)%a)
            if (ann(e)%pval <= 0) call fail(e, 'this multiple subscript is not translated yet')
            t%pval = ann(e)%pval
        case (N_COND)
            ! (c ? a : b): the alternatives' type; one with arrays is computed
            ! before its statement, which must allow that.
            do j = 1, nkids(e)
                ta = type_expr(kid(e, j))
                if (mod(j, 2) == 0 .or. j == nkids(e)) then
                    if (nodes(kid(e, j))%kind == N_NAME .and. nodes(kid(e, j))%name == '$nil') cycle
                    if (t%ty == TT_NONE) t = ta
                end if
            end do
            if (t%ty == TT_DERIVED) call fail(e, 'conditional expressions of derived type are not translated yet')
            if (t%rank > 0 .and. .not. hoist_ok) &
                call fail(e, 'a conditional expression of arrays here is not translated yet')
        case default
            call fail(e, 'this expression is not translated yet')
        end select
        call store_ann(e, t)
    end function type_expr

    !> ann(e) = t, with the specific procedure of a generic only on the
    !> reference that resolved it (spec_src), not on the expressions that
    !> contain it (or are its value, as parentheses are).
    subroutine store_ann(e, t)
        integer, value :: e
        type(tinfo_t), intent(inout) :: t
        if (allocated(t%specific) .and. spec_src /= e) deallocate (t%specific)
        ann(e) = t
    end subroutine store_ann

    recursive integer function literal_kind(text, default, e, ty) result(k)
        character(*), intent(in) :: text
        integer, value :: default, e, ty
        integer :: u, id, ios
        k = default
        u = index(text, '_')
        if (u == 0) return
        read (text(u + 1:), *, iostat=ios) k
        if (ios == 0) return
        k = default
        id = lookup(text(u + 1:), cur_scope)
        if (id > 0) then
            if (syms(id)%known) then
                k = int(syms(id)%value)
                syms(id)%as_kind = ior(syms(id)%as_kind, kind_for(ty))
                return
            end if
        end if
        call fail(e, 'the kind of literal "'//text//'" is not a known constant')
    end function literal_kind

    function promote(a, b) result(t)
        type(tinfo_t), intent(in) :: a, b
        type(tinfo_t) :: t
        if (a%ty == b%ty) then
            t = a
            t%kind = max(a%kind, b%kind)
        else if (a%ty == TT_COMPLEX .or. b%ty == TT_COMPLEX) then
            t%ty = TT_COMPLEX
            t%kind = max(merge(a%kind, 0, a%ty /= TT_INT), merge(b%kind, 0, b%ty /= TT_INT))
        else if (a%ty == TT_REAL) then
            t = a
        else
            t = b
        end if
    end function promote

    !> The Fortran backend: the type of component reference e (x%c), or of a
    !> type parameter inquiry.
    recursive function type_component(e) result(t)
        integer, value :: e
        type(tinfo_t) :: t
        type(tinfo_t) :: tp, ts
        integer :: id, c, j, r
        t = tinfo_t()
        tp = type_expr(nodes(e)%a)
        if (tp%ty == TT_NONE) return
        if (tp%ty == TT_COMPLEX .and. nkids(e) == 0 .and. &
            (nodes(e)%name == 're' .or. nodes(e)%name == 'im')) then
            ! A complex part designator, z%re or z%im (F2008): REAL of z's
            ! kind and shape.
            t = tp
            t%ty = TT_REAL
            return
        end if
        if (tp%ty /= TT_DERIVED) then
            call fail(e, 'a component of something not a structure')
            return
        end if
        id = tp%dts
        if (id == 0) id = lookup(tp%dt, cur_scope)
        if (id == 0) then
            call fail(e, 'type "'//tp%dt//'" is not known here')
            return
        end if
        c = find_in(nodes(e)%name, syms(id)%inner)
        if (c == 0 .and. syms(id)%tpscope /= 0 .and. nkids(e) == 0) then
            ! A type parameter inquiry: a constant.
            c = find_in(nodes(e)%name, syms(id)%tpscope)
            if (c /= 0) then
                t%ty = TT_INT
                t%kind = 4
                t%inquiry = .true.
                t%pval = syms(c)%value
                return
            end if
        end if
        if (c == 0) then
            call fail(e, 'type "'//tp%dt//'" has no component "'//nodes(e)%name//'"')
            return
        end if
        t = syms(c)%t
        if (nodes(e)%ival == -6) then
            call fail(e, 'procedure pointer components are not translated yet')
            return
        end if
        if (nkids(e) > 0) then
            if (t%rank == 0) then
                ! A substring of a CHARACTER component.
                do j = 1, nkids(e)
                    ts = type_expr(kid(e, j))
                end do
            else
                r = 0
                do j = 1, nkids(e)
                    ts = type_expr(kid(e, j))
                    if (nodes(kid(e, j))%kind == N_RANGE .or. ts%rank > 0) r = r + 1
                end do
                t%rank = r
            end if
        end if
        t%rank = t%rank + tp%rank
    end function type_component

    !> The multiple subscripts (F2023) of array reference e, of rank rank:
    !> each N_MULTI gets the number of subscripts it stands for (ann%pval),
    !> which the emitter writes out; a variable or an array constructor.
    subroutine count_multi(e, rank)
        integer, value :: e, rank
        integer :: j, k, nother, nmulti, x
        integer, allocatable :: sz(:)
        allocate (sz(nkids(e)))
        sz = -1
        nother = 0
        nmulti = 0
        do j = 1, nkids(e)
            k = kid(e, j)
            if (nodes(k)%kind /= N_MULTI) then
                nother = nother + 1
                cycle
            end if
            nmulti = nmulti + 1
            x = nodes(k)%a
            if (nodes(x)%kind == N_RANGE) then
                sz(j) = max(part_size(nodes(x)%a), part_size(nodes(x)%b), part_size(nodes(x)%c))
            else
                sz(j) = part_size(x)
            end if
            if (sz(j) == -2) then
                call fail(k, 'a multiple subscript of this expression is not translated yet')
                return
            end if
        end do
        if (nmulti == 0) return
        if (nmulti == 1) then
            do j = 1, nkids(e)
                if (nodes(kid(e, j))%kind == N_MULTI) sz(j) = rank - nother
            end do
        else if (any(sz < 0 .and. [(nodes(kid(e, j))%kind == N_MULTI, j = 1, nkids(e))])) then
            call fail(e, 'several multiple subscripts of unknown sizes are not translated yet')
            return
        end if
        do j = 1, nkids(e)
            if (nodes(kid(e, j))%kind == N_MULTI) ann(kid(e, j))%pval = sz(j)
        end do
    contains
        !> -1 unknown, -2 not translatable, -3 absent.
        integer function part_size(p) result(n)
            integer, value :: p
            integer :: q
            n = -3
            if (p == 0) return
            n = -1
            if (nodes(p)%kind == N_NAME) return
            n = -2
            if (nodes(p)%kind /= N_ARRAY_CONS .or. nodes(p)%op /= 0) return
            do q = 1, nkids(p)
                if (nodes(kid(p, q))%kind == N_IMPLIED_DO) return
            end do
            n = nkids(p)
        end function part_size
    end subroutine count_multi

    !> name(args): an array element or section, a substring, a function call.
    recursive function type_call(e) result(t)
        integer, value :: e
        type(tinfo_t) :: t
        type(tinfo_t) :: ta
        integer :: id, j, r
        logical :: global
        t = tinfo_t()
        call note_call(e)
        id = lookup(nodes(e)%name, cur_scope)
        global = id == 0
        if (id > 0) global = syms(id)%scope == 1
        if (global) then
            if (implicit_on(cur_scope) .and. unit_dummy(nodes(e)%name)) then
                ! A dummy not declared, referenced as a function: a dummy
                ! function of its implicit type, as FORTRAN 77 has it
                ! (NSWC's SEPDE calls G(XI, YJ)), declared EXTERNAL.
                id = add_sym(nodes(e)%name, proc_scope(cur_top), W_FUNC)
                syms(id)%t = implicit_tinfo(nodes(e)%name, proc_scope(cur_top))
                call note_external_ref(id)
                do j = 1, nkids(e)
                    ta = type_expr(kid(e, j))
                end do
                t = syms(id)%t
                t%callee = CALLEE_PROC
                return
            end if
        end if
        if (id > 0) then
            ! (A function of the file that is also an intrinsic function, up
            ! to F2018, referenced by a unit that does not declare it: the
            ! intrinsic, as the standard has it, and as the compiler takes
            ! it (intrinsic_references); NSWC's RCOMP calls GAMMA.)
            ! So is one that a unit only gives a type (REAL GAMMA), which
            ! does not make it external; gfortran takes it so too.
            ! (And gfortran's IARGC and the like, INTEGER IARGC, with no
            ! arguments too.)
            if ((nkids(e) > 0 .or. gnu_function(nodes(e)%name)) .and. &
                ((syms(id)%scope == 1 .and. syms(id)%what == W_FUNC) .or. &
                (syms(id)%what == W_VAR .and. syms(id)%t%rank == 0 .and. syms(id)%t%ty /= TT_CHAR))) then
                if (index(STANDARD_FUNCTIONS, ' '//nodes(e)%name//' ') > 0) then
                    r = intrinsic_year(nodes(e)%name)
                    if (r >= 0 .and. r <= 2018 .and. (std_level == 0 .or. r <= std_level)) id = 0
                else if (gnu_function(nodes(e)%name) .and. std_level == 0) then
                    id = 0
                end if
            end if
        end if
        if (id > 0) then
            if (syms(id)%env_fn > 0) then
                ! PROCEDURE_NAME, SOURCE_FILE or SOURCE_LINE (F2028): a
                ! literal, or the text choosing between two.
                call env_reference(e, syms(id)%env_fn, t)
                return
            end if
            select case (syms(id)%what)
            case (W_VAR, W_PARAM)
                t = syms(id)%t
                t%callee = CALLEE_NONE
                if (t%rank == 0 .and. (t%ty /= TT_CHAR .or. not_substring(e)) .and. syms(id)%what == W_VAR .and. &
                    file_function(nodes(e)%name)) then
                    ! (A type declaration of an external function of the file,
                    ! referenced without EXTERNAL.)
                    syms(id)%what = W_FUNC
                    do j = 1, nkids(e)
                        ta = type_expr(kid(e, j))
                    end do
                    t%callee = CALLEE_PROC
                    return
                end if
                if (t%rank == 0 .and. (t%ty /= TT_CHAR .or. not_substring(e)) .and. syms(id)%what == W_VAR .and. &
                    unit_dummy(nodes(e)%name)) then
                    ! (A dummy given only a type, referenced as a function: a
                    ! dummy function, as FORTRAN 77 has it.)
                    syms(id)%what = W_FUNC
                    do j = 1, nkids(e)
                        ta = type_expr(kid(e, j))
                    end do
                    t%callee = CALLEE_PROC
                    return
                end if
                if (t%rank == 0) then
                    if (t%ty /= TT_CHAR) call fail(e, 'scalar "'//nodes(e)%name//'" has subscripts')
                    do j = 1, nkids(e)
                        ta = type_expr(kid(e, j))
                    end do
                    return
                end if
                call count_multi(e, t%rank)
                r = 0
                do j = 1, nkids(e)
                    ta = type_expr(kid(e, j))
                    if (nodes(kid(e, j))%kind == N_MULTI) then
                        if (nodes(nodes(kid(e, j))%a)%kind == N_RANGE) r = r + int(ann(kid(e, j))%pval)
                    else if (nodes(kid(e, j))%kind == N_RANGE .or. ta%rank > 0) then
                        r = r + 1
                    end if
                end do
                t%rank = r
                return
            case (W_FUNC)
                t = syms(id)%t
                if (syms(id)%scope == 1) call note_external_ref(id)
                r = 0
                do j = 1, nkids(e)
                    ta = type_expr(kid(e, j))
                    r = max(r, ta%rank)
                end do
                if (syms(id)%elemental .and. t%rank == 0) t%rank = r
                if (t%ty == TT_NONE) call fail(e, 'the type of function "'//nodes(e)%name//'" is not known')
                t%callee = merge(CALLEE_STMT_FN, CALLEE_PROC, syms(id)%stmt_fn)
                if (syms(id)%scope /= 1 .and. .not. syms(id)%stmt_fn) t%proc = interface_node(syms(id)%pnode)
                return
            case (W_GENERIC)
                do j = 1, nkids(e)
                    ta = type_expr(kid(e, j))
                end do
                t = generic_call(id, e)
                t%callee = CALLEE_PROC
                return
            case (W_TYPE)
                ! A structure constructor (of a parameterized type: of the
                ! instance its type parameters, or their defaults, select).
                do j = 1, nkids(e)
                    ta = type_expr(kid(e, j))
                end do
                if (syms(syms(id)%t%dts)%pdt) then
                    id = instance(syms(id)%t%dts, e, cur_scope)
                    if (id == 0) then
                        call fail(e, 'this constructor of a parameterized type is not translated yet')
                        return
                    end if
                end if
                t = syms(id)%t
                t%rank = 0
                return
            case (W_EXT)
                ! An EXTERNAL procedure without a type, called as a function:
                ! of its implicit type, declared in the output.
                if (.not. implicit_on(cur_scope)) then
                    call fail(e, '"'//nodes(e)%name//'" is not a function here')
                    return
                end if
                do j = 1, nkids(e)
                    ta = type_expr(kid(e, j))
                end do
                syms(id)%what = W_FUNC
                syms(id)%t = implicit_tinfo(nodes(e)%name, cur_scope)
                call record_implicit(id)
                t = syms(id)%t
                t%callee = CALLEE_PROC
                return
            case default
                call fail(e, '"'//nodes(e)%name//'" is not a function here')
                return
            end select
        end if
        ! (gfortran's extensions with a standard equivalent: that equivalent.)
        call gnu_standard_form(e)
        ! (One that became an operation, as SIZEOF does: typed as that.)
        if (nodes(e)%kind /= N_CALL) then
            t = type_expr(e)
            return
        end if
        t = type_intrinsic(e)
        t%callee = CALLEE_INTRINSIC
    end function type_call

    ! ------------------------------------------------------------------ generics
    !> The result of reference e to generic g: that of the specific procedure
    !> its arguments (already typed) select.
    recursive function generic_call(g, e) result(t)
        integer, value :: g, e
        type(tinfo_t) :: t
        integer :: p
        type(tinfo_t) :: at(nkids(e))
        character(:), allocatable :: kw(:)
        integer :: j, r
        allocate (character(64) :: kw(nkids(e)))
        r = 0
        do j = 1, nkids(e)
            at(j) = ann_of(kid(e, j))
            kw(j) = ''
            if (nodes(kid(e, j))%kind == N_KWARG) kw(j) = nodes(kid(e, j))%name
            r = max(r, at(j)%rank)
        end do
        t = tinfo_t()
        p = pick_specific(g, at, kw)
        if (p == 0) then
            call fail(e, 'no specific procedure of generic "'//nodes(e)%name//'" was found for these arguments')
            return
        end if
        t = syms(p)%t
        if (syms(p)%elemental .and. t%rank == 0) t%rank = r
        if (t%ty == TT_NONE) call fail(e, 'the type of function "'//syms(p)%name//'" is not known')
        t%specific = syms(p)%name
        t%proc = interface_node(syms(p)%pnode)
        spec_src = e
    end function generic_call

    !> Reference e of PROCEDURE_NAME, SOURCE_FILE or SOURCE_LINE (which, an
    !> ENV_ code): rewritten as its value, a literal, and typed; with a
    !> CONTEXT known only at run time, a CHARACTER value written by the
    !> backend as trim(merge(full, short, context)) (env_text holds the text
    !> before the CONTEXT; no nodes are added, which the tables by node
    !> would not cover).
    recursive subroutine env_reference(e, which, t)
        integer, value :: e, which
        type(tinfo_t), intent(out) :: t
        character(:), allocatable :: short, full, msg
        integer :: line, ctx, ln
        logical :: known, value
        type(tinfo_t) :: tc
        call source_ref(e, which, 0, short, full, line, ctx, known, value, msg)
        if (len(msg) > 0) then
            call fail(e, msg)
            return
        end if
        if (known) then
            if (value) then
                call source_literal(e, which, full, line)
            else
                call source_literal(e, which, short, line)
            end if
            t = type_expr(e)
            return
        end if
        tc = type_expr(ctx)
        ln = max(len(short), len(full))
        t = tinfo_t()
        t%ty = TT_CHAR
        t%kind = 1
        t%env_text = 'trim(merge('//quoted(full//repeat(' ', ln - len(full)))//', '// &
                     quoted(short//repeat(' ', ln - len(short)))//', '
        ann(e) = t
    end subroutine env_reference

    !> CALL st of generic subroutine g: the specific its arguments select,
    !> kept in ann(st)%specific.
    recursive subroutine call_specific(st, g)
        integer, value :: st, g
        type(tinfo_t) :: at(nkids(st))
        character(64) :: kw(nkids(st))
        integer :: j, p
        do j = 1, nkids(st)
            at(j) = ann_of(kid(st, j))
            kw(j) = ''
            if (nodes(kid(st, j))%kind == N_KWARG) kw(j) = nodes(kid(st, j))%name
        end do
        p = pick_specific(g, at, kw)
        if (p > 0) then
            ann(st)%specific = syms(p)%name
            ann(st)%proc = interface_node(syms(p)%pnode)
        end if
    end subroutine call_specific

    !> An operator applied to a structure, or a defined operator: the result
    !> of the specific procedure of its OPERATOR interface that matches.
    recursive function generic_operator(e, ta, tb, nopnd) result(t)
        integer, value :: e, nopnd
        type(tinfo_t), intent(in) :: ta, tb
        type(tinfo_t) :: t
        type(tinfo_t) :: at(nopnd)
        character(64) :: kw(nopnd)
        character(:), allocatable :: sym, alt
        integer :: g, p
        t = tinfo_t()
        if (ta%ty == TT_NONE .or. tb%ty == TT_NONE) return
        call operator_names(nodes(e)%op, nodes(e)%kind == N_UNARY, nodes(e)%name, sym, alt)
        g = lookup('operator('//sym//')', cur_scope)
        if (g == 0 .and. len(alt) > 0) g = lookup('operator('//alt//')', cur_scope)
        if (g == 0) then
            call fail(e, 'no OPERATOR('//sym//') interface is known here')
            return
        end if
        if (syms(g)%what /= W_GENERIC) then
            call fail(e, 'no OPERATOR('//sym//') interface is known here')
            return
        end if
        at(1) = ta
        if (nopnd == 2) at(2) = tb
        kw = ''
        p = pick_specific(g, at, kw)
        if (p == 0) then
            call fail(e, 'no specific procedure of OPERATOR('//sym//') matches these operands')
            return
        end if
        t = syms(p)%t
        if (syms(p)%elemental .and. t%rank == 0) t%rank = max(ta%rank, tb%rank)
        t%specific = syms(p)%name
        spec_src = e
    end function generic_operator

    !> An intrinsic operator applied to operands of intrinsic types, which an
    !> OPERATOR interface extends (as + of CHARACTER values): whether one of
    !> its specifics matches them, and then its result t. (A specific may
    !> not match operands the intrinsic operation accepts, so a match is the
    !> defined operation.)
    recursive logical function defined_intrinsic_op(e, ta, tb, nopnd, t) result(yes)
        integer, value :: e, nopnd
        type(tinfo_t), intent(in) :: ta, tb
        type(tinfo_t), intent(inout) :: t
        type(tinfo_t) :: at(nopnd)
        character(64) :: kw(nopnd)
        character(:), allocatable :: sym, alt
        integer :: g, p
        yes = .false.
        if (ta%ty == TT_NONE .or. tb%ty == TT_NONE) return
        call operator_names(nodes(e)%op, nodes(e)%kind == N_UNARY, nodes(e)%name, sym, alt)
        g = lookup('operator('//sym//')', cur_scope)
        if (g == 0 .and. len(alt) > 0) g = lookup('operator('//alt//')', cur_scope)
        if (g == 0) return
        if (syms(g)%what /= W_GENERIC) return
        at(1) = ta
        if (nopnd == 2) at(2) = tb
        kw = ''
        p = pick_specific(g, at, kw)
        if (p == 0) return
        yes = .true.
        t = syms(p)%t
        if (syms(p)%elemental .and. t%rank == 0) t%rank = max(ta%rank, tb%rank)
        t%specific = syms(p)%name
        spec_src = e
    end function defined_intrinsic_op

    !> The spellings of an operator in OPERATOR(...): its symbol, and the
    !> other form of a relational one.
    subroutine operator_names(op, unary, name, sym, alt)
        integer, value :: op
        logical, intent(in) :: unary
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: sym, alt
        alt = ''
        select case (op)
        case (OP_ADD, OP_PLUS); sym = '+'
        case (OP_SUB, OP_NEG); sym = '-'
        case (OP_MUL); sym = '*'
        case (OP_DIV); sym = '/'
        case (OP_POW); sym = '**'
        case (OP_CONCAT); sym = '//'
        case (OP_EQ); sym = '=='; alt = '.eq.'
        case (OP_NE); sym = '/='; alt = '.ne.'
        case (OP_LT); sym = '<'; alt = '.lt.'
        case (OP_LE); sym = '<='; alt = '.le.'
        case (OP_GT); sym = '>'; alt = '.gt.'
        case (OP_GE); sym = '>='; alt = '.ge.'
        case (OP_AND); sym = '.and.'
        case (OP_OR); sym = '.or.'
        case (OP_EQV); sym = '.eqv.'
        case (OP_NEQV); sym = '.neqv.'
        case (OP_NOT); sym = '.not.'
        case default; sym = name
        end select
        if (unary) continue
    end subroutine operator_names

    !> The specific procedure of generic g that actual arguments of types at
    !> (with keywords kw, '' for positional ones) select, or 0. A
    !> nonelemental one is preferred to an elemental one.
    recursive integer function pick_specific(g, at, kw) result(p)
        integer, value :: g
        type(tinfo_t), intent(in) :: at(:)
        character(*), intent(in) :: kw(:)
        integer :: j, q, blk, pass
        blk = syms(g)%pnode
        do pass = 1, 2
            do j = 1, nkids(blk)
                q = lookup(nodes(kid(blk, j))%name, syms(g)%inner)
                if (q == 0) cycle
                if (syms(q)%what /= W_FUNC .and. syms(q)%what /= W_SUB) cycle
                if (syms(q)%elemental .neqv. pass == 2) cycle
                if (matches(q, at, kw)) then
                    p = q
                    return
                end if
            end do
        end do
        p = 0
    end function pick_specific

    !> Whether procedure q accepts actual arguments of types at.
    logical function matches(q, at, kw) result(yes)
        integer, value :: q
        type(tinfo_t), intent(in) :: at(:)
        character(*), intent(in) :: kw(:)
        integer :: args, j, d, k, ds
        yes = .false.
        if (syms(q)%pnode == 0) return
        args = nodes(syms(q)%pnode)%a
        if (size(at) > nkids(args)) return
        do j = 1, size(at)
            d = 0
            if (len_trim(kw(j)) == 0) then
                d = kid(args, j)
            else
                do k = 1, nkids(args)
                    if (nodes(kid(args, k))%name == trim(kw(j))) d = kid(args, k)
                end do
                if (d == 0) return
            end if
            ds = find_in(nodes(d)%name, syms(q)%inner)
            if (ds == 0) return
            if (at(j)%ty == TT_PROC) then
                if (syms(ds)%what == W_VAR .or. syms(ds)%what == W_PARAM) return
                cycle
            end if
            if (syms(ds)%t%ty /= at(j)%ty) return
            if (at(j)%ty == TT_DERIVED) then
                if (syms(ds)%t%dt /= at(j)%dt) return
            else if (at(j)%ty /= TT_CHAR) then
                if (syms(ds)%t%kind /= at(j)%kind) return
            end if
            if (syms(ds)%t%rank /= at(j)%rank .and. .not. (syms(q)%elemental .and. syms(ds)%t%rank == 0)) return
        end do
        ! The dummies without an actual argument must be OPTIONAL.
        do k = 1, nkids(args)
            if (k <= size(at)) then
                if (len_trim(kw(k)) == 0) cycle
            end if
            if (any(kw == nodes(kid(args, k))%name)) cycle
            ds = find_in(nodes(kid(args, k))%name, syms(q)%inner)
            if (ds == 0) cycle
            if (syms(ds)%dnode == 0) cycle
            if (iand(nodes(syms(ds)%dnode)%ival, int(DECL_OPTIONAL, kind=i8)) == 0) return
        end do
        yes = .true.
    end function matches

    !> The argument of intrinsic call e at position pos or with keyword kw (0
    !> when absent).
    integer function arg(e, pos, kw) result(a)
        integer, value :: e, pos
        character(*), intent(in) :: kw
        integer :: j, npos
        a = 0
        npos = 0
        do j = 1, nkids(e)
            if (nodes(kid(e, j))%kind == N_KWARG) then
                if (nodes(kid(e, j))%name == kw) then
                    a = nodes(kid(e, j))%a
                    return
                end if
            else
                npos = npos + 1
                if (npos == pos) then
                    a = kid(e, j)
                    return
                end if
            end if
        end do
    end function arg

    !> The Fortran backend: the type, kind and rank of a reference e to an
    !> intrinsic function, from those of its arguments.
    recursive function type_intrinsic(e) result(t)
        integer, value :: e
        type(tinfo_t) :: t
        type(tinfo_t) :: t1, t2, tk
        integer :: j, maxr, a1, a2, kexpr, dm
        integer(i8) :: k
        logical :: ok
        character(:), allocatable :: nm
        nm = nodes(e)%name
        t = tinfo_t()
        maxr = 0
        do j = 1, nkids(e)
            tk = type_expr(kid(e, j))
            if (nodes(kid(e, j))%kind /= N_KWARG .or. j == 1) then
                maxr = max(maxr, tk%rank)
            else if (nodes(kid(e, j))%name /= 'dim' .and. nodes(kid(e, j))%name /= 'kind') then
                maxr = max(maxr, tk%rank)
            end if
        end do
        a1 = arg(e, 1, first_keyword(nm))
        a2 = arg(e, 2, '')
        t1 = tinfo_t()
        t2 = tinfo_t()
        if (a1 /= 0) t1 = ann_of(a1)
        if (a2 /= 0) t2 = ann_of(a2)
        kexpr = arg(e, 0, 'kind')
        select case (nm)
        ! Elemental, of the first argument's type.
        case ('sin', 'cos', 'tan', 'asin', 'acos', 'atan', 'sinh', 'cosh', 'tanh', 'asinh', 'acosh', 'atanh', &
              'exp', 'log', 'log10', 'sqrt', 'mod', 'modulo', 'sign', 'dim', 'max', 'min', 'aint', 'anint', &
              'conjg', 'gamma', 'log_gamma', 'erf', 'erfc', 'erfc_scaled', 'hypot', 'atan2', 'adjustl', 'adjustr', &
              'merge', 'iand', 'ior', 'ieor', 'not', 'ishft', 'ishftc', 'ibset', 'ibclr', 'ibits', 'fraction', &
              'spacing', 'nearest', 'rrspacing', 'scale', 'set_exponent', 'bessel_j0', 'bessel_j1', 'bessel_y0', &
              'bessel_y1', 'shifta', 'shiftl', 'shiftr', 'dshiftl', 'dshiftr', 'merge_bits', 'sind', 'cosd', &
              'tand', 'asind', 'acosd', 'atand', 'atan2d', 'sinpi', 'cospi', 'tanpi', 'asinpi', 'acospi', &
              'atanpi', 'atan2pi')
            t = t1
            t%rank = maxr
        case ('bessel_jn', 'bessel_yn')
            ! (BESSEL_JN(N, X), elemental, of X's type; BESSEL_JN(N1, N2,
            ! X), the orders N1 to N2, of rank 1.)
            if (arg(e, 3, 'x') /= 0) then
                t = ann_of(arg(e, 3, 'x'))
                t%rank = 1
            else
                t = ann_of(arg(e, 2, 'x'))
                t%rank = maxr
            end if
        case ('abs')
            t = t1
            if (t%ty == TT_COMPLEX) t%ty = TT_REAL
            t%rank = maxr
        case ('dabs', 'dsqrt', 'dexp', 'dlog', 'dlog10', 'dsin', 'dcos', 'dtan', 'dasin', 'dacos', 'datan', &
              'datan2', 'dsinh', 'dcosh', 'dtanh', 'dmod', 'dsign', 'dint', 'dnint', 'dmax1', 'dmin1', 'ddim', 'dprod')
            t%ty = TT_REAL
            t%kind = 8
            t%rank = maxr
        case ('alog', 'alog10', 'amax1', 'amin1', 'amod', 'cabs', 'amax0', 'amin0')
            t%ty = TT_REAL
            t%kind = 4
            t%rank = maxr
        case ('csqrt', 'cexp', 'clog', 'csin', 'ccos')
            t%ty = TT_COMPLEX
            t%kind = 4
            t%rank = maxr
        case ('cdabs', 'zabs')
            t%ty = TT_REAL
            t%kind = 8
            t%rank = maxr
        case ('cdsqrt', 'zsqrt', 'cdexp', 'zexp', 'cdlog', 'zlog', 'cdsin', 'zsin', 'cdcos', 'zcos')
            t%ty = TT_COMPLEX
            t%kind = 8
            t%rank = maxr
        case ('iabs', 'isign', 'idim', 'max0', 'min0', 'idint', 'ifix', 'idnint', 'max1', 'min1', 'maskl', 'maskr')
            t%ty = TT_INT
            t%kind = 4
            if (nm == 'maskl' .or. nm == 'maskr') call kind_arg()
            t%rank = maxr
        case ('is_contiguous')
            t%ty = TT_LOGICAL
            t%kind = 4
        case ('and', 'or', 'xor')
            ! (gfortran's extensions: IAND, IOR, IEOR, or .AND., .OR., .NEQV.)
            call gnu_bitwise(e, t1%ty == TT_LOGICAL)
            t = t1
            t%rank = maxr
        case ('rand', 'etime', 'dtime', 'second')
            ! (gfortran's extensions, kept: gfortran has them.)
            t%ty = TT_REAL
            t%kind = 4
        case ('time', 'time8')
            t%ty = TT_INT
            t%kind = merge(4, 8, nm == 'time')
        case ('ctime', 'fdate')
            t%ty = TT_CHAR
            t%kind = 1
        case ('irand')
            t%ty = TT_INT
            t%kind = 4
        case ('loc')
            ! (gfortran's: an address.)
            t%ty = TT_INT
            t%kind = 8
        case ('transfer')
            ! MOLD's type; a scalar for a scalar MOLD without SIZE.
            dm = arg(e, 2, 'mold')
            if (dm /= 0) t = ann_of(dm)
            t%ord = 0
            t%rank = 0
            if (dm /= 0) then
                if (ann(dm)%rank > 0) t%rank = 1
            end if
            if (arg(e, 3, 'size') /= 0) t%rank = 1
            if (t%ty == TT_DERIVED) call fail(e, 'TRANSFER of derived types is not translated yet')
        case ('next', 'previous')
            t = t1
            t%ord = 0
            t%rank = maxr
        case ('null')
            ! (A disassociated pointer, of its context's type.)
            t%ty = TT_NONE
        case ('aimag')
            t = t1
            t%ty = TT_REAL
            t%rank = maxr
        case ('huge', 'tiny', 'epsilon')
            t = t1
            t%rank = 0
        case ('real', 'dble', 'float', 'sngl')
            t%ty = TT_REAL
            t%kind = 4
            if (t1%ty == TT_COMPLEX .and. nm == 'real') t%kind = t1%kind
            if (nm == 'dble') t%kind = 8
            if (nm == 'real' .and. a2 /= 0) kexpr = a2
            call kind_arg()
            t%rank = maxr
        case ('cmplx')
            t%ty = TT_COMPLEX
            t%kind = 4
            if (arg(e, 3, 'kind') /= 0) kexpr = arg(e, 3, 'kind')
            call kind_arg()
            t%rank = maxr
        case ('dcmplx')
            ! (An extension: written as CMPLX of kind dp, with dp_kinds.)
            if (.not. dp_kinds) call fail(e, 'intrinsic "dcmplx" is not translated yet')
            t%ty = TT_COMPLEX
            t%kind = 8
            t%rank = maxr
        case ('int', 'nint', 'floor', 'ceiling')
            t%ty = TT_INT
            t%kind = 4
            if (a2 /= 0) kexpr = a2
            call kind_arg()
            t%rank = maxr
        case ('logical')
            t%ty = TT_LOGICAL
            t%kind = 4
            if (a2 /= 0) kexpr = a2
            call kind_arg()
            t%rank = maxr
        case ('char', 'achar')
            t%ty = TT_CHAR
            t%kind = 1
            t%rank = maxr
        case ('ichar', 'iachar', 'len', 'len_trim', 'index', 'scan', 'verify', 'exponent', 'leadz', 'trailz', &
              'popcnt', 'poppar')
            t%ty = TT_INT
            t%kind = 4
            if (nm == 'len') maxr = 0
            t%rank = maxr
        case ('btest', 'lge', 'lgt', 'lle', 'llt', 'bge', 'bgt', 'ble', 'blt', 'is_iostat_end', 'is_iostat_eor', &
              'out_of_range')
            t%ty = TT_LOGICAL
            t%kind = 4
            t%rank = maxr
        case ('kind', 'digits', 'precision', 'range', 'radix', 'minexponent', 'maxexponent', 'bit_size', &
              'storage_size', 'selected_int_kind', 'selected_real_kind', 'command_argument_count', 'size', &
              'selected_char_kind', &
              'selected_logical_kind', 'rank', &
              'new_line_count')
            t%ty = TT_INT
            t%kind = 4
            if (nm == 'size') call kind_arg()
        case ('lbound', 'ubound', 'shape')
            t%ty = TT_INT
            t%kind = 4
            call kind_arg()
            t%rank = 1
            if (nm /= 'shape' .and. arg(e, 2, 'dim') /= 0) t%rank = 0
        case ('present', 'allocated', 'associated', 'same_type_as', 'extends_type_of')
            t%ty = TT_LOGICAL
            t%kind = 4
        case ('sum', 'product', 'maxval', 'minval', 'norm2', 'iall', 'iany', 'iparity')
            t = t1
            dm = arg(e, 2, 'dim')
            if (dm /= 0) then
                if (ann(dm)%ty == TT_LOGICAL) dm = 0
            end if
            t%rank = reduced(t1%rank, dm)
        case ('any', 'all', 'count', 'parity')
            if (nm == 'count') then
                t%ty = TT_INT
                t%kind = 4
            else
                ! (Of the kind of the mask.)
                t%ty = TT_LOGICAL
                t%kind = t1%kind
                if (t%kind == 0) t%kind = 4
            end if
            t%rank = reduced(t1%rank, arg(e, 2, 'dim'))
        case ('maxloc', 'minloc', 'findloc')
            t%ty = TT_INT
            t%kind = 4
            dm = arg(e, merge(3, 2, nm == 'findloc'), 'dim')
            if (dm /= 0) then
                if (ann(dm)%ty == TT_LOGICAL) dm = 0
            end if
            if (dm /= 0) then
                t%rank = t1%rank - 1
            else
                t%rank = 1
            end if
        case ('dot_product')
            t = promote(t1, t2)
            if (t1%ty == TT_LOGICAL) t = t1
            t%rank = 0
        case ('matmul')
            t = promote(t1, t2)
            if (t1%ty == TT_LOGICAL) t = t1
            t%rank = t1%rank + t2%rank - 2
        case ('transpose', 'cshift', 'eoshift')
            t = t1
        case ('spread')
            t = t1
            t%rank = t1%rank + 1
        case ('pack')
            t = t1
            t%rank = 1
        case ('unpack')
            t = t1
            t%rank = t2%rank
        case ('reshape')
            t = t1
            a2 = arg(e, 2, 'shape')
            t%rank = 0
            if (a2 /= 0) then
                if (nodes(a2)%kind == N_ARRAY_CONS) then
                    t%rank = nkids(a2)
                    do j = 1, nkids(a2)
                        if (nodes(kid(a2, j))%kind == N_IMPLIED_DO .or. ann(kid(a2, j))%rank > 0) t%rank = 0
                    end do
                else if (ann(a2)%rank == 1) then
                    call fail(e, 'RESHAPE with a shape not given by an array constructor is not translated yet')
                end if
            end if
            if (t%rank == 0) call fail(e, 'the rank of this RESHAPE is not known')
        case ('trim', 'repeat', 'new_line')
            t%ty = TT_CHAR
            t%kind = 1
        case default
            call fail(e, 'intrinsic "'//nm//'" is not translated yet')
        end select
    contains
        subroutine kind_arg()
            if (kexpr == 0) return
            call note_kind_name(kexpr, cur_scope, t%ty)
            call const_int(kexpr, cur_scope, k, ok)
            if (.not. ok) then
                call fail(kexpr, 'a kind that is not a known constant is not translated yet')
                return
            end if
            t%kind = int(k)
        end subroutine kind_arg
        integer function reduced(r, dimarg)
            integer, value :: r, dimarg
            reduced = 0
            if (dimarg /= 0) reduced = max(r - 1, 0)
        end function reduced
    end function type_intrinsic

    function first_keyword(nm) result(kw)
        character(*), intent(in) :: nm
        character(:), allocatable :: kw
        select case (nm)
        case ('sum', 'product', 'maxval', 'minval', 'maxloc', 'minloc', 'findloc', 'any', 'all', 'count', &
              'size', 'lbound', 'ubound', 'shape', 'pack', 'spread', 'transpose', 'cshift', 'eoshift', 'norm2', &
              'parity', 'iall', 'iany', 'iparity', 'allocated')
            kw = 'array'
        case ('reshape', 'transfer')
            kw = 'source'
        case ('matmul', 'dot_product')
            kw = 'matrix_a'
        case ('merge')
            kw = 'tsource'
        case default
            kw = 'x'
        end select
    end function first_keyword

    function ann_of(n) result(t)
        integer, value :: n
        type(tinfo_t) :: t
        t = ann(n)
        if (.not. allocated(t%dt)) t%dt = ''
    end function ann_of

    ! ------------------------------------------------------------------ constants
    !> The value of INTEGER constant expression e in scope s, as kinds need.
    recursive subroutine const_int(e, s, v, ok)
        integer, value :: e, s
        integer(i8), intent(out) :: v
        logical, intent(out) :: ok
        integer :: id, ios, a
        integer(i8) :: x, y
        type(tinfo_t) :: t
        ok = .false.
        v = 0
        select case (nodes(e)%kind)
        case (N_INT)
            if (index(nodes(e)%name, '_') > 0) return
            read (nodes(e)%name, *, iostat=ios) v
            ok = ios == 0
        case (N_NAME)
            id = lookup(nodes(e)%name, s)
            if (id == 0) return
            ok = syms(id)%known
            v = syms(id)%value
        case (N_UNARY)
            if (nodes(e)%op /= OP_NEG .and. nodes(e)%op /= OP_PLUS) return
            call const_int(nodes(e)%a, s, x, ok)
            v = merge(-x, x, nodes(e)%op == OP_NEG)
        case (N_BINARY)
            call const_int(nodes(e)%a, s, x, ok)
            if (.not. ok) return
            call const_int(nodes(e)%b, s, y, ok)
            if (.not. ok) return
            select case (nodes(e)%op)
            case (OP_ADD); v = x + y
            case (OP_SUB); v = x - y
            case (OP_MUL); v = x*y
            case default; ok = .false.
            end select
        case (N_CALL)
            select case (nodes(e)%name)
            case ('kind')
                if (nkids(e) /= 1) return
                a = kid(e, 1)
                if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
                id = cur_scope
                cur_scope = s
                t = type_expr(a)
                cur_scope = id
                if (t%ty == TT_NONE .or. t%ty == TT_DERIVED) return
                v = t%kind
                ok = .true.
            case ('selected_real_kind')
                call real_kind(e, s, v, ok)
            case ('selected_int_kind')
                if (nkids(e) /= 1) return
                call const_int(plain(kid(e, 1)), s, x, ok)
                if (.not. ok) return
                v = int_kind_for(x)
            case ('selected_logical_kind')
                if (nkids(e) /= 1) return
                call const_int(plain(kid(e, 1)), s, x, ok)
                if (.not. ok) return
                v = logical_kind_for(x)
            end select
        end select
    end subroutine const_int

    integer function plain(k)
        integer, value :: k
        plain = k
        if (nodes(k)%kind == N_KWARG) plain = nodes(k)%a
    end function plain

    !> SELECTED_REAL_KIND(p, r, radix), of sfort's kinds 4 and 8.
    recursive subroutine real_kind(e, s, v, ok)
        integer, value :: e, s
        integer(i8), intent(out) :: v
        logical, intent(out) :: ok
        integer(i8) :: p, r, radix
        integer :: j, k, npos
        p = 0
        r = 0
        radix = 2
        npos = 0
        ok = .true.
        do j = 1, nkids(e)
            k = kid(e, j)
            if (nodes(k)%kind == N_KWARG) then
                if (nodes(k)%name == 'p') call const_int(nodes(k)%a, s, p, ok)
                if (nodes(k)%name == 'r') call const_int(nodes(k)%a, s, r, ok)
                if (nodes(k)%name == 'radix') call const_int(nodes(k)%a, s, radix, ok)
            else
                npos = npos + 1
                if (npos == 1) call const_int(k, s, p, ok)
                if (npos == 2) call const_int(k, s, r, ok)
                if (npos == 3) call const_int(k, s, radix, ok)
            end if
            if (.not. ok) return
        end do
        v = real_kind_for(p, r, radix)
    end subroutine real_kind

end module sf_typing
