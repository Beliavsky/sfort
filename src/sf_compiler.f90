! SPDX-License-Identifier: MIT
! Semantic analysis and bytecode generation.
!
! Every expression is compiled to instructions whose result lands in a typed
! slot. Constant expressions (PARAMETER values, initializers, kind selectors)
! are compiled the same way, executed immediately on the VM and then
! discarded, so compile-time and run-time arithmetic cannot disagree.
!
! Array expressions are scalarized. An elemental expression such as
! 2*x + sqrt(y) becomes one loop over a linear element index whose body is the
! ordinary scalar code for one element. Before the loop, "leaves" that are not
! elemental (array sections, constructors, transformational intrinsics) are
! evaluated into temporary arrays, and scalar subexpressions are evaluated
! once. All leaves then have the same shape and contiguous element order, so
! the loop index addresses each of them directly. Reductions such as SUM use
! the same loop with an accumulator, so they reuse the scalar operations and
! their checks.
!
! Functions are PURE or ELEMENTAL, live in modules and take INTENT(IN)
! arguments; subroutines may also have INTENT(OUT) and INTENT(INOUT)
! arguments, which are copied back after the call (or, for whole arrays,
! share the caller's storage). Procedures are not recursive, so each has fixed storage for
! its arguments, result and locals, like FORTRAN 77. A call copies scalar
! arguments into the function's argument slots, lets array arguments share the
! caller's storage, jumps to the function, and copies the scalar result or
! takes over the array result. Locals are undefined again on every entry.
! Function signatures are collected before any body is compiled, so functions
! may call each other in any order; recursion is reported at compile time.
module sf_compiler
    use sf_base
    use sf_ast
    use sf_bytecode
    use sf_vm, only: vm_run, ib, rb, lb, cb, zb, arrs
    use sf_format, only: format_t, parse_format
    implicit none
    private
    public :: compile_program, implicit_typing, repl_skip_line, repl_storage, add_native_module

    ! Implicit typing is off unless --implicit-typing is given: every scope
    ! starts as if it said IMPLICIT NONE.
    logical :: implicit_typing = .false.

    integer, parameter :: TY_NONE = 0, TY_I4 = 1, TY_I8 = 2, TY_R4 = 3, TY_R8 = 4, TY_L = 5, TY_STR = 6, &
                          TY_DT = 7, TY_C4 = 8, TY_C8 = 9

    type :: val_t
        integer :: slot = 0, ty = TY_NONE
    end type val_t

    type :: sym_t
        character(:), allocatable :: name
        integer :: ty = TY_NONE, slot = 0, scope = 0
        logical :: is_param = .false.
        logical :: active_do = .false.
        ! Arrays: rank > 0, arr = array number.
        integer :: rank = 0, arr = 0
        logical :: is_alloc = .false.
        ! Implied-DO variable of an array constructor (a construct entity).
        logical :: is_implied = .false.
        ! A function (index into procs), or an INTENT(IN) dummy argument.
        integer :: proc = 0
        logical :: intent_in = .false.
        ! An OPTIONAL dummy argument: the logical slot telling whether it is present.
        integer :: pres = 0
        ! A CHARACTER scalar of deferred length (len=:), which takes the length
        ! of each value assigned; otherwise values are padded or truncated.
        logical :: cdeferred = .false.
        ! A variable of derived type dt (ty = TY_DT), or the name of a type.
        integer :: dt = 0
        logical :: is_type = .false.
        ! An external procedure with an explicit interface (block) in this scope.
        logical :: iface = .false.
        ! An associate name for an expression (or an unchangeable variable).
        logical :: assoc_value = .false.
        ! A generic name (index into generics), possibly also a specific one.
        integer :: gen = 0
        ! A POINTER (a scalar one is held as an array of one element, and its
        ! uses are rewritten to that element), and a TARGET.
        logical :: is_pointer = .false., ptr_scalar = .false., is_target = .false.
        ! A pointer to derived type ptr_dt: the pointer itself (ty = TY_DT, its
        ! slot the handle), or a handle (INTEGER leaf of a pointer component).
        integer :: ptr_dt = 0
        ! A polymorphic (CLASS) entity, which is a handle too; is_any for
        ! CLASS(*), whose value is its dynamic type * ANY_SHIFT + its object.
        logical :: is_class = .false., is_any = .false.
        ! A procedure dummy or pointer: the slot with the number of the
        ! procedure (0 for none); proc is the procedure giving its interface.
        integer :: pslot = 0
        ! The leaf of a procedure pointer component: its entry in the table of
        ! their interfaces.
        integer :: ppc_iface = 0
        ! A module variable (global); PROTECTED in its module, or an imported
        ! PROTECTED variable (which cannot be changed here).
        logical :: is_global = .false., protected_decl = .false., is_protected = .false.
        ! In a module: access given by an attribute (1 public, 2 private,
        ! 0 none), and the result once the module is complete.
        integer :: access = 0
        logical :: is_private = .false.
    end type sym_t

    type :: name_t
        character(:), allocatable :: s
    end type name_t

    ! A function: its dummy arguments and result. dstore and rstore are a
    ! slot for a scalar or an array number for an array.
    integer, parameter :: INTENT_IN = 1, INTENT_OUT = 2, INTENT_INOUT = 3

    type :: proc_t
        character(:), allocatable :: name, rname
        integer :: node = 0, scope = 0
        logical :: elemental = .false., is_sub = .false., pure = .true.
        integer :: nd = 0
        type(name_t), allocatable :: dname(:)
        integer, allocatable :: dty(:), drank(:), dstore(:), dintent(:)
        ! OPTIONAL dummies, and the slot each one's presence is passed in.
        logical, allocatable :: dopt(:)
        integer, allocatable :: dpres(:)
        integer :: rty = 0, rrank = 0, rstore = 0, rshape = 0
        ! Dummies as declared (a derived-type dummy is expanded above into one
        ! dummy per leaf): names, types (0 or a derived type), ranks, intents,
        ! and the first expanded dummy of each.
        integer :: ono = 0
        type(name_t), allocatable :: oname(:)
        integer, allocatable :: odt(:), orank(:), ointent(:), ofirst(:)
        ! A derived-type result: its type and the storage of its leaves.
        integer :: rdt = 0
        integer, allocatable :: rl_store(:)
        ! Storage that callers use: arguments, presence flags and result. For a
        ! recursive procedure it is separate from the storage of the body
        ! (dstore, dpres, rstore, rl_store), which belongs to its frame.
        integer, allocatable :: xstore(:), xpres(:), xrl(:)
        integer :: xrstore = 0
        logical :: recursive = .false.
        integer :: frame = 0
        ! Dummies that are ALLOCATABLE arrays, and deferred-length CHARACTER.
        logical, allocatable :: dalloc(:), ddefer(:)
        ! POINTER dummies (a scalar one is held as an array of one element).
        logical, allocatable :: dpointer(:), dptr_scalar(:)
        ! Pointers to derived type dptr_dt: the dummy is the handle; dcls for
        ! CLASS(t) dummies, which are handles as well.
        integer, allocatable :: dptr_dt(:)
        logical, allocatable :: dcls(:), dany(:)
        ! A dummy procedure: the procedure giving its interface (0 for other
        ! dummies), and whether it is a procedure pointer.
        integer, allocatable :: dproc(:)
        logical, allocatable :: dprocptr(:)
        ! The result type of a dummy procedure with an implicit interface
        ! (TY_NONE for a subroutine, or not known).
        integer, allocatable :: dprocty(:)
        ! The placeholder interface of dummy procedures with implicit
        ! interfaces; or one made from a call through such a dummy.
        logical :: implicit_iface = .false., made_iface = .false.
        ! Dummies as declared that are CLASS(t).
        logical, allocatable :: oclass(:)
        ! Explicit-shape or assumed-size dummy arrays: the N_SHAPE (else 0).
        integer, allocatable :: dshape(:)
        ! An abstract interface (no body).
        logical :: abstract_iface = .false.
        ! The scope of the body, and for an internal procedure its host (0 for
        ! the main program).
        integer :: body_scope = 0, host = -1
        ! A CHARACTER result: deferred length, or a length expression
        ! evaluated on entry (0 when the length is constant).
        logical :: rcdeferred = .false.
        integer :: rlen_node = 0
        logical :: ralloc = .false.
        integer :: entry = 0
        ! Calls emitted before the entry was known, to patch.
        integer, allocatable :: pending(:)
        integer :: npending = 0
    end type proc_t

    ! A leaf of a derived type: an intrinsic-type component, with nested
    ! types expanded; its dimensions are its own followed by those of the
    ! enclosing components.
    type :: leaf_t
        character(:), allocatable :: path
        integer :: ty = 0, clen = -1, rank = 0
        integer(i8) :: lo(MAX_RANK) = 1, ext(MAX_RANK) = 0
        ! A constant slot with the default value, or 0.
        integer :: init_slot = 0
        ! An ALLOCATABLE array component, or a deferred-length CHARACTER one.
        logical :: alloc = .false., deferred = .false.
        ! A POINTER component (a scalar one has rank 1, of one element).
        logical :: pointer = .false., ptr_scalar = .false.
        ! A pointer to derived type ptr_dt (the leaf is its handle), CLASS or not;
        ! owned for an ALLOCATABLE component, which assignment copies deeply.
        integer :: ptr_dt = 0
        logical :: is_class = .false., owned = .false., is_any = .false.
        ! A procedure pointer component: its entry in the table of their
        ! interfaces, and whether the object is not passed (NOPASS).
        integer :: pproc = 0
        logical :: nopass = .false.
    end type leaf_t

    type :: comp_t
        character(:), allocatable :: name
        integer :: ty = 0, dt = 0, rank = 0, leaf0 = 0, nleaf = 0
        ! A pointer to derived type ptr_dt (its one leaf is the handle).
        integer :: ptr_dt = 0
        integer(i8) :: lo(MAX_RANK) = 1, ext(MAX_RANK) = 0
    end type comp_t

    ! A type-bound procedure: the binding, the procedure's name (looked up in
    ! the scope of the type's definition), the PASS argument ('' for the first).
    type :: binding_t
        character(:), allocatable :: name, proc, pass_arg
        logical :: nopass = .false.
        ! Inherited from the parent type (until overridden), DEFERRED; scope
        ! is that of the type whose definition gave the procedure.
        logical :: inherited = .false., deferred = .false.
        integer :: scope = 0
    end type binding_t

    type :: tgen_t
        character(:), allocatable :: name
        type(name_t), allocatable :: names(:)
    end type tgen_t

    type :: dtype_t
        character(:), allocatable :: name
        type(comp_t), allocatable :: comps(:)
        type(leaf_t), allocatable :: leaves(:)
        integer :: ncomp = 0, nleaf = 0
        type(binding_t), allocatable :: binds(:)
        integer :: nbind = 0, scope = 0
        ! GENERIC bindings: a generic name (or operator) and its bindings.
        type(tgen_t), allocatable :: tgens(:)
        integer :: ntgen = 0
        ! Objects allocated through pointers: a hidden array of this type
        ! (symbol heap, in scope) with heap_count objects (an INTEGER slot).
        integer :: heap = 0, heap_count = 0
        ! Type extension: the parent type (its component is comps(1)), the
        ! root of the hierarchy, and ABSTRACT.
        integer :: parent = 0, root = 0
        logical :: abstract = .false.
        ! The root's heap: every leaf array of the hierarchy (which all grow
        ! together) and the dynamic type of each object.
        integer, allocatable :: cols(:)
        integer :: ncols = 0, tid_arr = 0
        ! FINAL subroutines (not inherited), the node naming them (for
        ! messages), and whether the type needs finalization (0 not known yet,
        ! 1 being found, 2 yes, 3 no).
        type(name_t), allocatable :: finals(:)
        integer :: fin_node = 0, fin_state = 0
        ! Finalization of an object nested in one of the same type (a
        ! recursive type) is compiled once, out of line: its entry, the slot
        ! of the handle passed to it, and how deep it is being expanded inline.
        integer :: fin_entry = 0, fin_g = 0, fin_busy = 0
    end type dtype_t

    ! A designator of derived type or of a leaf: the hidden variable's path,
    ! and per level (variable, component, component, ...) the node with its
    ! subscripts (0 for none) and its rank.
    type :: sref_t
        character(:), allocatable :: path
        integer :: dt = 0, nlev = 0, base = 0, leaf_ty = 0, substring = 0
        integer :: lev_node(16) = 0, lev_rank(16) = 0
    end type sref_t

    type :: module_t
        character(:), allocatable :: name
        integer :: scope = 0
    end type module_t

    ! Evaluated subscripts of an array reference. kind: 1 scalar (s1 = slot),
    ! 2 triplet (s1, s2, s3 = lower, upper, stride slots or 0), 3 vector
    ! subscript (s1 = array).
    type :: subs_t
        integer :: nd = 0
        integer :: kind(MAX_RANK) = 0, s1(MAX_RANK) = 0, s2(MAX_RANK) = 0, s3(MAX_RANK) = 0
    end type subs_t

    ! An element loop being generated.
    type :: loop_t
        integer :: idx = 0, cnt = 0, init = 0, body = 0, saved_loop = 0, saved_idx = 0
    end type loop_t

    type :: scope_t
        integer :: parent = 0
        logical :: implicit_none = .false.
        ! Whether the source says IMPLICIT NONE (rather than sfort's default).
        logical :: none_stated = .false.
    end type scope_t

    ! Enclosing DO constructs, for EXIT and CYCLE.
    type :: construct_t
        character(:), allocatable :: name
        integer :: exits(256) = 0, cycles(256) = 0
        integer :: nexit = 0, ncycle = 0
        ! A DO loop, or a BLOCK or ASSOCIATE construct (left only by a named EXIT).
        logical :: loop = .true.
    end type construct_t

    type(sym_t), allocatable :: syms(:)
    integer :: nsyms = 0
    type(scope_t), allocatable :: scopes(:)
    integer :: nscopes = 0, cur_scope = 0
    type(construct_t), allocatable :: cstack(:)
    integer :: depth = 0
    logical :: const_mode = .false.
    ! Source position of the statement or expression being compiled.
    integer :: at_line = 0, at_col = 0

    ! Element loop whose body is being generated (0 = none) and the slot of its
    ! linear index. Nodes prepared for that loop have prep_loop(n) == cur_loop:
    ! prep_kind 1 = scalar evaluated before the loop (prep_slot, prep_ty),
    ! 2 = array leaf (prep_slot = array number).
    integer :: cur_loop = 0, cur_idx = 0, nloops = 0
    integer, allocatable :: prep_loop(:), prep_kind(:), prep_slot(:), prep_ty(:)
    ! Leaves of the loops being prepared, as a stack of array numbers.
    integer, allocatable :: leaves(:)
    integer :: nleaves = 0

    type(proc_t), allocatable :: procs(:)
    integer :: nprocs = 0
    type(module_t), allocatable :: mods(:)
    integer :: nmods = 0
    ! Function being compiled (0 = the main program) and the scope of the
    ! current program unit, which receives implicitly typed variables.
    integer :: cur_proc = 0, unit_scope = 0
    ! The scope of the external procedures, the parent of every program unit's.
    integer :: ext_scope = 0

    ! Statement labels of the program unit being compiled, and GO TOs waiting
    ! for them. path is the nesting of blocks (gen_block calls) where the
    ! label or branch is: a branch may go only to its own block or an
    ! enclosing one.
    type :: label_t
        integer :: num = 0, pc = 0, depth = 0, line = 0, col = 0
        integer, allocatable :: path(:)
    end type label_t
    type(label_t), allocatable :: labels(:), branches(:)

    ! Generic interfaces: the specific procedures, by name until resolved in
    ! the generic's scope, then by procedure number.
    type :: generic_t
        character(:), allocatable :: name
        integer :: scope = 0, nspec = 0, line = 0, col = 0
        type(name_t), allocatable :: names(:)
        integer, allocatable :: pids(:)
        logical :: resolved = .false.
    end type generic_t
    type(generic_t), allocatable :: generics(:)
    integer :: ngenerics = 0
    ! GENERIC type-bound bindings anywhere (for operators and assignment).
    integer :: ntgens_total = 0

    ! Calls through dispatch tables: the declared type, the binding, the
    ! procedure of the declared type (whose arguments the call sets) and the
    ! index of the passed-object argument.
    type :: dispatch_t
        integer :: table = 0, dt = 0, base = 0, pass = 0
        character(:), allocatable :: binding
    end type dispatch_t
    type(dispatch_t), allocatable :: dispatches(:)
    integer :: ndispatch = 0
    ! Stubs that call an overriding procedure for its base: base, override, pc.
    integer, allocatable :: stubs(:, :)
    integer :: nstubs = 0
    ! Structures copied into the heap for a CLASS dummy, to copy back after
    ! the call: the handle's symbol, the actual argument, its type, and
    ! whether to copy back.
    type :: copyback_t
        integer :: hsym = 0, actual = 0, dt = 0
        logical :: back = .false.
        ! For a CLASS(*) dummy: hsym holds the value, row the object.
        logical :: any = .false.
        integer :: row = 0
        ! For a CLASS array dummy: hsym is the array of handles.
        logical :: arr = .false.
    end type copyback_t
    type(copyback_t) :: copybacks(256)
    integer :: ncopyback = 0

    ! The types that hold intrinsic values in CLASS(*), by TY_ code.
    integer :: wrapper(0:TY_C8) = 0
    ! REPL: the statements of the main program before this line are compiled
    ! but jumped over (they ran in earlier steps); 0 for none. The scope of
    ! the main program.
    integer :: repl_skip_line = 0, main_scope = 0

    ! Native modules (see sf_native): the name of each, the source text of
    ! its library around the wrappers (the modules before it and its own text;
    ! its END MODULE line), and the wrappers written so far. native_cur is the
    ! library of the module whose procedures are being compiled, or 0.
    type :: native_mod_t
        character(:), allocatable :: name, head, tail, wrappers
    end type native_mod_t
    type(native_mod_t), allocatable :: native_mods(:)
    integer :: native_cur = 0

    ! While set, an assignment to a CLASS(*) entity stores the value itself.
    logical :: raw_any = .false.
    ! Calls through procedure dummies and pointers: the interface of each
    ! table, and the procedures that may be called through them.
    integer :: nptab = 0, nptarget = 0
    integer, allocatable :: ptab_iface(:), ptargets(:)
    ! The placeholder interface of dummy procedures with implicit interfaces,
    ! and the interfaces made from calls through them (by signature).
    integer :: implicit_pid = 0
    type(name_t), allocatable :: made_keys(:)
    integer, allocatable :: made_pids(:)
    ! The interfaces of procedure pointer components.
    type(name_t), allocatable :: ppc_names(:)
    integer, allocatable :: ppc_scopes(:), ppc_pids(:)

    ! Set for one assignment into an object (not a new allocation).
    logical :: into_object = .false.

    ! Finalization: whether any type has FINAL subroutines; the local
    ! variables to finalize on leaving (names, in order of declaration); the
    ! function results to finalize after the statement; nesting of BLOCKs;
    ! the user's assignment statement being compiled (its target is
    ! finalized first).
    integer :: nfinals_total = 0, nfinloc = 0, npend_fin = 0, fin_blocks = 0, fin_depth = 0
    type(name_t), allocatable :: finloc(:), pend_fin(:)
    integer, allocatable :: pend_fin_dt(:)
    logical :: user_assign = .false., assign_user = .false.

    ! While set, scalar pointers are not rewritten to their element (in
    ! pointer assignment, NULLIFY, ASSOCIATED, ALLOCATE and DEALLOCATE).
    logical :: keep_pointers = .false.
    integer :: nlabels = 0, nbranches = 0
    integer :: blk_stack(512), blk_depth = 0, blk_count = 0
    ! Calls between functions: caller, callee and the source position.
    integer, allocatable :: edges(:, :)
    integer :: nedges = 0
    integer :: env_scope = 0
    ! Compiling the specification part of a module.
    logical :: in_module = .false.
    ! The entity being declared has static storage: in a module or the main
    ! program, or a SAVE local of a procedure (kept from call to call).
    logical :: static_decl = .false.
    type(dtype_t), allocatable :: dtypes(:)
    integer :: ndtypes = 0
    ! Hidden variables (structure temporaries, constants) and the last
    ! structure function result fetched.
    integer :: nhidden = 0
    character(:), allocatable :: last_hidden
    ! Length of the CHARACTER entities of the declaration being processed:
    ! a constant (>= 0), or -1 (deferred, assumed or computed on entry).
    integer :: decl_clen = 1
    integer :: decl_len_node = 0
    logical :: len_is_star = .false., len_is_colon = .false.

contains

    ! Compile a file: its modules (with their functions), then the main
    ! program. The code starts with a jump over the functions to the program.
    subroutine compile_program(root)
        integer, intent(in) :: root
        integer :: i, u, pc, main, start
        allocate (cstack(64))
        allocate (prep_loop(size(nodes)), prep_kind(size(nodes)), prep_slot(size(nodes)), prep_ty(size(nodes)))
        prep_loop = 0
        allocate (leaves(256))
        allocate (scopes(16))
        allocate (procs(16), mods(8), edges(4, 64))
        nscopes = 0
        start = emit(OP_JMP, 0, 0, 0, 0, 0, 1, 1)
        ! External procedures are in a scope that encloses all program units.
        ext_scope = push_scope(0)
        cur_scope = ext_scope
        call make_wrappers()
        main = 0
        ! Module specifications and signatures, then those of the external
        ! procedures (which may use modules), then all the bodies.
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_MODULE) then
                call compile_module(u, .false.)
            else if (nodes(u)%kind == N_PROGRAM) then
                main = u
            end if
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_FUNCTION) then
                cur_scope = ext_scope
                unit_scope = ext_scope
                cur_proc = 0
                call declare_function(u, ext_scope)
            end if
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_MODULE) call compile_module(u, .true.)
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_FUNCTION) call compile_function(find_proc(u))
        end do
        call patch_target(start, prog%nc + 1)
        call compile_main(main)
        call check_recursion()
        call check_finals()
        call build_dispatch()
        call build_ptabs()
        call finish_native()
    end subroutine compile_program

    ! REPL: the storage to keep from one step to the next, after compiling: the
    ! variables of the main program, of modules and of procedures (by
    ! qualified name), the heaps of derived types and their object counts.
    subroutine repl_storage(names, isarr, banks, ids, kinds)
        type(string_t), allocatable, intent(out) :: names(:)
        logical, allocatable, intent(out) :: isarr(:)
        integer, allocatable, intent(out) :: banks(:), ids(:), kinds(:)
        integer :: i, n, sc, k, dt
        character(:), allocatable :: label, nm
        allocate (names(nsyms + ndtypes), isarr(nsyms + ndtypes), banks(nsyms + ndtypes), ids(nsyms + ndtypes), &
                  kinds(nsyms + ndtypes))
        n = 0
        do i = 1, nsyms
            if (syms(i)%is_param .or. syms(i)%is_type .or. syms(i)%proc > 0 .or. syms(i)%gen > 0) cycle
            if (syms(i)%slot == 0 .and. syms(i)%arr == 0) cycle
            nm = syms(i)%name
            if (nm(1:1) == '$') then
                if (index(nm, '$heap#') /= 1 .and. index(nm, '$tid#') /= 1) cycle
            end if
            sc = syms(i)%scope
            label = scope_label(sc)
            if (label == '-') cycle
            n = n + 1
            names(n)%s = label//nm
            if (syms(i)%arr > 0 .and. (syms(i)%rank > 0 .or. syms(i)%slot == 0)) then
                isarr(n) = .true.
                ids(n) = syms(i)%arr
                banks(n) = prog%arrays(syms(i)%arr)%bank
                kinds(n) = prog%arrays(syms(i)%arr)%kind
            else
                ! (A structure's storage is its leaves; a handle's is its $h.)
                if (syms(i)%ty == TY_DT .or. syms(i)%ty == TY_NONE) then
                    n = n - 1
                    cycle
                end if
                isarr(n) = .false.
                ids(n) = syms(i)%slot
                banks(n) = bank_of(syms(i)%ty)
                kinds(n) = kind_of(syms(i)%ty)
            end if
            ! The same storage under another name (as by USE) is kept once.
            do k = 1, n - 1
                if ((isarr(k) .eqv. isarr(n)) .and. banks(k) == banks(n) .and. ids(k) == ids(n)) then
                    n = n - 1
                    exit
                end if
            end do
        end do
        do dt = 1, ndtypes
            if (dtypes(dt)%heap_count == 0 .or. dtypes(dt)%root /= dt) cycle
            n = n + 1
            names(n)%s = 'count '//dtypes(dt)%name
            isarr(n) = .false.
            ids(n) = dtypes(dt)%heap_count
            banks(n) = BANK_INT
            kinds(n) = 8
        end do
        names = names(1:n)
        isarr = isarr(1:n)
        banks = banks(1:n)
        ids = ids(1:n)
        kinds = kinds(1:n)
    contains
        function scope_label(s0) result(l)
            integer, intent(in) :: s0
            character(:), allocatable :: l
            integer :: j
            ! The main program's variables keep their own names.
            l = ''
            if (s0 == main_scope) return
            do j = 1, nmods
                if (mods(j)%scope == s0) then
                    l = mods(j)%name//'::'
                    return
                end if
            end do
            do j = 1, nprocs
                if (procs(j)%body_scope == s0) then
                    l = procs(j)%name//'::'
                    return
                end if
            end do
            l = '-'
        end function scope_label
    end subroutine repl_storage

    integer function push_scope(parent) result(sc)
        integer, intent(in) :: parent
        type(scope_t), allocatable :: tmp(:)
        if (nscopes == size(scopes)) then
            allocate (tmp(2*size(scopes)))
            tmp(1:nscopes) = scopes(1:nscopes)
            call move_alloc(tmp, scopes)
        end if
        nscopes = nscopes + 1
        sc = nscopes
        scopes(sc)%parent = parent
        scopes(sc)%implicit_none = .not. implicit_typing
        scopes(sc)%none_stated = .false.
        if (parent > 0) then
            scopes(sc)%implicit_none = scopes(parent)%implicit_none
            scopes(sc)%none_stated = scopes(parent)%none_stated
        end if
    end function push_scope

    subroutine compile_main(root)
        integer, intent(in) :: root
        integer :: i, s, pc, msc, jskip
        logical :: in_spec, seen_decl
        cur_scope = push_scope(ext_scope)
        unit_scope = cur_scope
        main_scope = cur_scope
        jskip = 0
        cur_proc = 0
        call begin_labels()
        in_spec = .true.
        seen_decl = .false.
        do i = 1, nkids(root)
            s = kid(root, i)
            call locate(s)
            select case (nodes(s)%kind)
            case (N_USE)
                if (.not. in_spec .or. seen_decl) call error('USE statements must come first')
                call import_use(s)
            case (N_IMPLICIT_NONE)
                if (.not. in_spec .or. seen_decl) call error('IMPLICIT NONE must come before other declarations')
                scopes(cur_scope)%implicit_none = .true.
                scopes(cur_scope)%none_stated = .true.
                seen_decl = .true.
            case (N_DECL)
                if (.not. in_spec) call error('declarations must come before executable statements')
                seen_decl = .true.
                call declare(s)
            case (N_TYPEDEF)
                if (.not. in_spec) call error('type definitions must come before executable statements')
                seen_decl = .true.
                call compile_typedef(s)
            case (N_DATA)
                call gen_data(s)
            case (N_INTERFACE)
                call declare_interface(s)
            case (N_CONTAINS)
                exit
            case default
                ! A copy of cur_scope, which declare_internals changes.
                msc = cur_scope
                if (in_spec) call declare_internals(root, msc)
                in_spec = .false.
                if (repl_skip_line > 0) then
                    if (nodes(s)%line < repl_skip_line .and. jskip == 0) then
                        jskip = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                    else if (nodes(s)%line >= repl_skip_line .and. jskip > 0) then
                        call patch_target(jskip, prog%nc + 1)
                        jskip = -1
                    end if
                end if
                call gen_stmt(s)
            end select
        end do
        msc = cur_scope
        if (in_spec) call declare_internals(root, msc)
        call locate(root)
        if (jskip > 0) call patch_target(jskip, prog%nc + 1)
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call resolve_labels()
        call compile_internals(root)
        cur_scope = msc
        unit_scope = msc
    end subroutine compile_main

    ! The internal procedures of host (a program or procedure) whose scope is
    ! sc: their signatures, declared in the host's scope when its executable
    ! part begins, and later their bodies, which see the host's entities.
    subroutine declare_internals(host, sc)
        integer, intent(in) :: host, sc
        integer :: c, i, saved_proc
        c = internal_part(host)
        if (c == 0) return
        saved_proc = cur_proc
        do i = 1, nkids(c)
            call declare_function(kid(c, i), sc)
            procs(nprocs)%host = saved_proc
            if (saved_proc > 0) then
                if (procs(saved_proc)%pure .and. .not. procs(nprocs)%pure) &
                    call error_at(kid(c, i), 'internal procedure "'//procs(nprocs)%name//'" of pure '// &
                                  kind_word(saved_proc)//' "'//procs(saved_proc)%name//'" must be PURE')
            end if
        end do
        cur_proc = saved_proc
        cur_scope = sc
        unit_scope = sc
    end subroutine declare_internals

    recursive subroutine compile_internals(host)
        integer, intent(in) :: host
        integer :: c, i
        c = internal_part(host)
        if (c == 0) return
        do i = 1, nkids(c)
            call compile_function(find_proc(kid(c, i)))
        end do
    end subroutine compile_internals

    integer function internal_part(host) result(c)
        integer, intent(in) :: host
        c = 0
        if (nkids(host) == 0) return
        if (nodes(kid(host, nkids(host)))%kind == N_CONTAINS) c = kid(host, nkids(host))
    end function internal_part

    ! ------------------------------------------------------------ modules
    ! A module: with bodies false its specification part and the signatures of
    ! its procedures; with bodies true, the bodies of its procedures.
    subroutine compile_module(m, bodies)
        integer, intent(in) :: m
        logical, intent(in) :: bodies
        integer :: i, s, sc, first_fn
        type(module_t), allocatable :: tmp(:)
        logical :: seen_decl, default_private, seen_default
        if (bodies) then
            do i = 1, nmods
                if (mods(i)%name == nodes(m)%name) sc = mods(i)%scope
            end do
            do i = 1, nkids(m)
                if (nodes(kid(m, i))%kind /= N_FUNCTION) cycle
                cur_scope = sc
                unit_scope = sc
                native_cur = native_index(nodes(m)%name)
                call compile_function(find_proc(kid(m, i)))
                native_cur = 0
            end do
            cur_scope = sc
            unit_scope = sc
            return
        end if
        do i = 1, nmods
            if (mods(i)%name == nodes(m)%name) call error_at(m, 'module "'//nodes(m)%name//'" is defined twice')
        end do
        sc = push_scope(ext_scope)
        cur_scope = sc
        unit_scope = sc
        cur_proc = 0
        if (nmods == size(mods)) then
            allocate (tmp(2*size(mods)))
            tmp(1:nmods) = mods(1:nmods)
            call move_alloc(tmp, mods)
        end if
        nmods = nmods + 1
        mods(nmods)%name = nodes(m)%name
        mods(nmods)%scope = sc
        seen_decl = .false.
        default_private = .false.
        seen_default = .false.
        in_module = .true.
        first_fn = nkids(m) + 1
        do i = 1, nkids(m)
            s = kid(m, i)
            call locate(s)
            select case (nodes(s)%kind)
            case (N_USE)
                if (seen_decl) call error('USE statements must come first')
                call import_use(s)
            case (N_ACCESS)
                seen_decl = .true.
                if (nkids(s) == 0) then
                    if (seen_default) call error('the default accessibility of the module is given twice')
                    seen_default = .true.
                    default_private = nodes(s)%ival == 1
                end if
            case (N_IMPLICIT_NONE)
                if (seen_decl) call error('IMPLICIT NONE must come before other declarations')
                scopes(sc)%implicit_none = .true.
                scopes(sc)%none_stated = .true.
                seen_decl = .true.
            case (N_TYPEDEF)
                seen_decl = .true.
                call compile_typedef(s)
            case (N_DECL)
                seen_decl = .true.
                call declare(s)
            case (N_DATA)
                call gen_data(s)
            case (N_INTERFACE)
                call declare_interface(s)
            case (N_FUNCTION)
                first_fn = i
                exit
            case default
                call error('executable statements are not allowed in a module')
            end select
        end do
        in_module = .false.
        ! Signatures first, so that the functions may call each other in any order.
        do i = first_fn, nkids(m)
            call declare_function(kid(m, i), sc)
        end do
        call resolve_access(m, sc, first_fn - 1, default_private)
        if (native_index(nodes(m)%name) > 0) call check_native_module(m, sc)
        cur_scope = sc
        unit_scope = sc
    end subroutine compile_module

    ! ------------------------------------------------------------ native modules
    ! Called before compiling: module name is native, with the text of its
    ! library before and after the wrappers.
    subroutine add_native_module(name, head, tail)
        character(*), intent(in) :: name, head, tail
        type(native_mod_t), allocatable :: tmp(:)
        integer :: n
        if (.not. allocated(native_mods)) allocate (native_mods(0))
        n = size(native_mods)
        allocate (tmp(n + 1))
        tmp(1:n) = native_mods
        tmp(n + 1)%name = name
        tmp(n + 1)%head = head
        tmp(n + 1)%tail = tail
        tmp(n + 1)%wrappers = ''
        call move_alloc(tmp, native_mods)
    end subroutine add_native_module

    integer function native_index(name) result(k)
        character(*), intent(in) :: name
        if (allocated(native_mods)) then
            do k = 1, size(native_mods)
                if (native_mods(k)%name == name) return
            end do
        end if
        k = 0
    end function native_index

    ! A native module may not have variables: the library would have its own.
    subroutine check_native_module(m, sc)
        integer, intent(in) :: m, sc
        integer :: id
        do id = 1, nsyms
            if (syms(id)%scope /= sc) cycle
            if (syms(id)%is_param .or. syms(id)%is_type .or. syms(id)%proc > 0 .or. syms(id)%gen > 0) cycle
            if (syms(id)%slot == 0 .and. syms(id)%arr == 0) cycle
            if (syms(id)%name(1:1) == '$') cycle
            call error_at(m, 'native module "'//nodes(m)%name//'" cannot have variables, such as "'// &
                          syms(id)%name//'" (its library would keep its own copy)')
        end do
    end subroutine check_native_module

    ! The libraries' sources, once every procedure has its wrapper.
    subroutine finish_native()
        integer :: k
        if (.not. allocated(native_mods)) return
        prog%nlibs = size(native_mods)
        allocate (prog%libs(prog%nlibs))
        do k = 1, prog%nlibs
            prog%libs(k)%name = native_mods(k)%name
            prog%libs(k)%source = native_mods(k)%head//native_mods(k)%wrappers//native_mods(k)%tail
        end do
    end subroutine finish_native

    ! Why procedure pid cannot be called natively, or ''.
    function native_unsupported(pid) result(why)
        integer, intent(in) :: pid
        character(:), allocatable :: why
        integer :: i
        why = ''
        do i = 1, procs(pid)%ono
            if (procs(pid)%odt(i) /= 0) then
                why = 'argument "'//procs(pid)%oname(i)%s//'" is of derived type'
                return
            end if
        end do
        do i = 1, procs(pid)%nd
            if (procs(pid)%dproc(i) > 0) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is a procedure'
            else if (procs(pid)%dptr_dt(i) > 0 .or. procs(pid)%dany(i) .or. procs(pid)%dty(i) == TY_DT) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is of derived type'
            else if (procs(pid)%dty(i) == TY_STR) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is CHARACTER'
            else if (procs(pid)%dalloc(i)) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is ALLOCATABLE'
            else if (procs(pid)%dpointer(i)) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is a POINTER'
            end if
            if (len(why) > 0) return
        end do
        if (procs(pid)%is_sub) return
        if (procs(pid)%rty == TY_STR) then
            why = 'its result is CHARACTER'
        else if (procs(pid)%rty == TY_DT) then
            why = 'its result is of derived type'
        else if (procs(pid)%ralloc .or. (procs(pid)%rrank > 0 .and. procs(pid)%rshape == 0)) then
            why = 'its result is an ALLOCATABLE or POINTER array'
        end if
    end function native_unsupported

    ! The body of procedure pid of native module lib: a call of its wrapper,
    ! which is added to the library's source.
    subroutine gen_native(pid, lib)
        integer, intent(in) :: pid, lib
        character(:), allocatable :: why, name
        type(native_t) :: nt
        type(native_t), allocatable :: tmp(:)
        integer :: i, n, pc, msg
        name = procs(pid)%name
        why = native_unsupported(pid)
        if (len(why) > 0) then
            msg = new_string('native procedure "'//name//'" cannot be called from sfort: '//why// &
                             ' (not supported yet)')
            pc = emit(OP_NATIVE, 0, 0, msg, 0, 0, at_line, at_col)
            return
        end if
        nt%name = name
        nt%symbol = 'sfort_w_'//name
        nt%lib = lib
        n = procs(pid)%nd
        if (.not. procs(pid)%is_sub) n = n + 1
        allocate (nt%args(n))
        do i = 1, procs(pid)%nd
            nt%args(i)%name = procs(pid)%dname(i)%s
            nt%args(i)%bank = bank_of(procs(pid)%dty(i))
            nt%args(i)%store = procs(pid)%dstore(i)
            nt%args(i)%rank = procs(pid)%drank(i)
            if (procs(pid)%dopt(i)) nt%args(i)%pres = procs(pid)%dpres(i)
            select case (procs(pid)%dintent(i))
            case (INTENT_IN); nt%args(i)%intent = 1
            case (INTENT_OUT); nt%args(i)%intent = 2
            case default; nt%args(i)%intent = 3
            end select
        end do
        if (.not. procs(pid)%is_sub) then
            nt%args(n)%name = procs(pid)%rname
            nt%args(n)%bank = bank_of(procs(pid)%rty)
            nt%args(n)%store = procs(pid)%rstore
            nt%args(n)%rank = procs(pid)%rrank
            nt%args(n)%intent = 2
        end if
        if (.not. allocated(prog%natives)) allocate (prog%natives(0))
        allocate (tmp(prog%nnative + 1))
        tmp(1:prog%nnative) = prog%natives(1:prog%nnative)
        tmp(prog%nnative + 1) = nt
        call move_alloc(tmp, prog%natives)
        prog%nnative = prog%nnative + 1
        pc = emit(OP_NATIVE, 0, prog%nnative, 0, 0, 0, at_line, at_col)
        native_mods(lib)%wrappers = native_mods(lib)%wrappers//native_wrapper(pid)
    end subroutine gen_native

    ! The wrapper of procedure pid: a BIND(C) subroutine taking the addresses
    ! of sfort's storage of the arguments and result (8-byte INTEGER, REAL and
    ! COMPLEX, default LOGICAL) and the extents of the arrays, converting to
    ! and from the dummies' kinds where they differ. An absent OPTIONAL
    ! argument has a null address, which gives a disassociated pointer or an
    ! unallocated variable, so it is absent in the call too.
    function native_wrapper(pid) result(w)
        integer, intent(in) :: pid
        character(:), allocatable :: w, call_args, decl, setup, back, p, v, shp, name, nl
        integer :: i, n, r, o, ty, intent
        logical :: conv, is_result
        nl = new_line('a')
        name = procs(pid)%name
        decl = ''
        setup = ''
        back = ''
        call_args = ''
        n = procs(pid)%nd
        if (.not. procs(pid)%is_sub) n = n + 1
        o = 1
        do i = 1, n
            is_result = i > procs(pid)%nd
            if (is_result) then
                ty = procs(pid)%rty
                r = procs(pid)%rrank
                intent = INTENT_OUT
            else
                ty = procs(pid)%dty(i)
                r = procs(pid)%drank(i)
                intent = procs(pid)%dintent(i)
            end if
            p = 'sf_p'//istr(i)
            v = 'sf_v'//istr(i)
            conv = (ty == TY_I4 .or. ty == TY_R4 .or. ty == TY_C4) .and. .not. is_result
            shp = ''
            if (r > 0) shp = '('//repeat(':,', r - 1)//':)'
            decl = decl//'        '//storage_type(ty)//', pointer :: '//p//shp//nl
            if (conv) decl = decl//'        '//exact_type(ty)//', allocatable :: '//v//shp//nl
            setup = setup//'        nullify ('//p//')'//nl
            setup = setup//'        if (sf_assoc(sf_argv('//istr(i)//'))) then'//nl
            if (r > 0) then
                setup = setup//'            call sf_cfp(sf_argv('//istr(i)//'), '//p//', sf_dims('//istr(o)//':'// &
                        istr(o + r - 1)//'))'//nl
                o = o + r
            else
                setup = setup//'            call sf_cfp(sf_argv('//istr(i)//'), '//p//')'//nl
            end if
            if (conv) setup = setup//'            '//v//' = '//convert_to(ty, p)//nl
            setup = setup//'        end if'//nl
            if (is_result) cycle
            if (len(call_args) > 0) call_args = call_args//', &'//nl//'            '
            if (conv) then
                call_args = call_args//procs(pid)%dname(i)%s//'='//v
                if (intent /= INTENT_IN) back = back//'        if (allocated('//v//')) '//p//' = '//v//nl
            else
                call_args = call_args//procs(pid)%dname(i)%s//'='//p
            end if
        end do
        w = '    subroutine sfort_w_'//name//'(sf_argv, sf_dims) bind(c, name="sfort_w_'//name//'")'//nl// &
            '        use, intrinsic :: iso_c_binding, only: sf_cptr => c_ptr, sf_i64 => c_int64_t, '// &
            'sf_cfp => c_f_pointer, sf_assoc => c_associated'//nl// &
            '        type(sf_cptr), intent(in) :: sf_argv(*)'//nl// &
            '        integer(sf_i64), intent(in) :: sf_dims(*)'//nl//decl//setup
        if (procs(pid)%is_sub) then
            w = w//'        call '//name//'('//call_args//')'//nl
        else
            w = w//'        sf_p'//istr(n)//' = '//name//'('//call_args//')'//nl
        end if
        w = w//back//'        flush (6)'//nl//'    end subroutine sfort_w_'//name//nl
    contains
        function istr(k) result(t)
            integer, intent(in) :: k
            character(:), allocatable :: t
            t = int_str(int(k, i8))
        end function istr
    end function native_wrapper

    function storage_type(ty) result(t)
        integer, intent(in) :: ty
        character(:), allocatable :: t
        select case (ty)
        case (TY_I4, TY_I8); t = 'integer(8)'
        case (TY_R4, TY_R8); t = 'real(8)'
        case (TY_C4, TY_C8); t = 'complex(8)'
        case default; t = 'logical'
        end select
    end function storage_type

    function exact_type(ty) result(t)
        integer, intent(in) :: ty
        character(:), allocatable :: t
        select case (ty)
        case (TY_I4); t = 'integer(4)'
        case (TY_R4); t = 'real(4)'
        case default; t = 'complex(4)'
        end select
    end function exact_type

    function convert_to(ty, x) result(t)
        integer, intent(in) :: ty
        character(*), intent(in) :: x
        character(:), allocatable :: t
        select case (ty)
        case (TY_I4); t = 'int('//x//', 4)'
        case (TY_R4); t = 'real('//x//', 4)'
        case default; t = 'cmplx('//x//', kind=4)'
        end select
    end function convert_to


    ! Apply the PUBLIC and PRIVATE statements among the first nspec
    ! statements of module m to the entities of its scope sc.
    subroutine resolve_access(m, sc, nspec, default_private)
        integer, intent(in) :: m, sc, nspec
        logical, intent(in) :: default_private
        integer :: i, j, s, id, want
        do id = 1, nsyms
            if (syms(id)%scope == sc) syms(id)%is_private = default_private
        end do
        do id = 1, nsyms
            if (syms(id)%scope /= sc .or. syms(id)%access == 0) cycle
            syms(id)%is_private = syms(id)%access == 2
        end do
        do i = 1, nspec
            s = kid(m, i)
            if (nodes(s)%kind /= N_ACCESS) cycle
            want = merge(2, 1, nodes(s)%ival == 1)
            do j = 1, nkids(s)
                call locate(kid(s, j))
                id = find_in_scope(sc, nodes(kid(s, j))%name)
                if (id == 0) call error('"'//nodes(kid(s, j))%name//'" in a '// &
                                        trim(merge('PRIVATE', 'PUBLIC ', want == 2))// &
                                        ' statement is not an entity of module "'//nodes(m)%name//'"')
                if (syms(id)%access /= 0 .and. syms(id)%access /= want) &
                    call error('"'//syms(id)%name//'" is declared both PUBLIC and PRIVATE')
                syms(id)%access = want
                syms(id)%is_private = want == 2
            end do
        end do
    end subroutine resolve_access

    logical function in_module_scope(sc)
        integer, intent(in) :: sc
        integer :: i
        in_module_scope = .false.
        do i = 1, nmods
            if (mods(i)%scope == sc) in_module_scope = .true.
        end do
    end function in_module_scope

    integer function find_proc(node) result(pid)
        integer, intent(in) :: node
        do pid = 1, nprocs
            if (procs(pid)%node == node) return
        end do
        pid = 0
    end function find_proc

    integer function find_in_scope(sc, name) result(id)
        integer, intent(in) :: sc
        character(*), intent(in) :: name
        do id = 1, nsyms
            if (syms(id)%scope == sc) then
                if (syms(id)%name == name) return
            end if
        end do
        id = 0
    end function find_in_scope

    ! USE: make the module's entities (or those listed in ONLY) visible in the
    ! current scope, under their local names.
    subroutine import_use(u)
        integer, intent(in) :: u
        integer :: msc, i, j, k, id
        character(:), allocatable :: mname, local, remote
        mname = nodes(u)%name
        msc = 0
        do i = 1, nmods
            if (mods(i)%name == mname) msc = mods(i)%scope
        end do
        if (nodes(u)%op == 1 .or. (msc == 0 .and. mname == 'iso_fortran_env')) then
            if (mname /= 'iso_fortran_env') &
                call error('intrinsic module "'//mname//'" is not supported; only ISO_FORTRAN_ENV is')
            msc = intrinsic_env()
        end if
        if (msc == 0) call error('module "'//mname//'" is not defined; a module must come before its use')
        if (nodes(u)%ival == 1) then
            do k = 1, nkids(u)
                j = kid(u, k)
                local = nodes(j)%name
                remote = local
                if (nodes(j)%a /= 0) remote = nodes(nodes(j)%a)%name
                id = find_in_scope(msc, remote)
                if (id == 0) call error_at(j, 'module "'//mname//'" has no entity named "'//remote//'"')
                if (syms(id)%is_private) call error_at(j, '"'//remote//'" is PRIVATE in module "'//mname//'"')
                call import_symbol(id, local)
            end do
        else
            do k = 1, nkids(u)
                j = kid(u, k)
                id = find_in_scope(msc, nodes(nodes(j)%a)%name)
                if (id == 0) &
                    call error_at(j, 'module "'//mname//'" has no entity named "'//nodes(nodes(j)%a)%name//'"')
                if (syms(id)%is_private) &
                    call error_at(j, '"'//nodes(nodes(j)%a)%name//'" is PRIVATE in module "'//mname//'"')
            end do
            do id = 1, nsyms
                if (syms(id)%scope /= msc) cycle
                if (syms(id)%is_private) cycle
                ! Components come with their structure; hidden names stay hidden.
                if (index(syms(id)%name, '%') > 0 .or. syms(id)%name(1:1) == '$') cycle
                local = syms(id)%name
                do k = 1, nkids(u)
                    j = kid(u, k)
                    if (nodes(nodes(j)%a)%name == syms(id)%name) local = nodes(j)%name
                end do
                call import_symbol(id, local)
            end do
        end if
    end subroutine import_use

    recursive subroutine import_symbol(id, local)
        integer, intent(in) :: id
        character(*), intent(in) :: local
        type(sym_t) :: s0
        integer :: old, nid, m, lid
        s0 = syms(id)
        old = find_in_scope(cur_scope, local)
        if (old > 0) then
            if (syms(old)%gen > 0 .and. s0%gen > 0) then
                ! The same generic name from two modules: one generic with both.
                if (syms(old)%gen /= s0%gen) syms(old)%gen = merged_generic(syms(old)%gen, s0%gen, local)
                return
            end if
            if (syms(old)%proc == s0%proc .and. syms(old)%slot == s0%slot .and. syms(old)%arr == s0%arr .and. &
                syms(old)%dt == s0%dt .and. (syms(old)%is_type .eqv. s0%is_type)) return
            call error('"'//local//'" is already declared')
        end if
        nid = add_symbol(local, s0%ty, s0%slot, s0%is_param)
        syms(nid)%rank = s0%rank
        syms(nid)%arr = s0%arr
        syms(nid)%is_alloc = s0%is_alloc
        syms(nid)%proc = s0%proc
        syms(nid)%dt = s0%dt
        syms(nid)%is_type = s0%is_type
        syms(nid)%is_global = s0%is_global
        syms(nid)%cdeferred = s0%cdeferred
        syms(nid)%is_protected = s0%protected_decl .or. s0%is_protected
        syms(nid)%gen = s0%gen
        syms(nid)%is_pointer = s0%is_pointer
        syms(nid)%ptr_scalar = s0%ptr_scalar
        syms(nid)%is_target = s0%is_target
        syms(nid)%ptr_dt = s0%ptr_dt
        syms(nid)%is_class = s0%is_class
        syms(nid)%is_any = s0%is_any
        syms(nid)%pslot = s0%pslot
        ! A structure variable brings its components, under the local name.
        if (s0%ty == TY_DT .and. .not. s0%is_type .and. s0%proc == 0) then
            do m = 1, dtypes(s0%dt)%nleaf
                lid = find_in_scope(s0%scope, s0%name//'%'//dtypes(s0%dt)%leaves(m)%path)
                if (lid > 0) call import_symbol(lid, local//'%'//dtypes(s0%dt)%leaves(m)%path)
            end do
        end if
    end subroutine import_symbol

    ! The intrinsic module ISO_FORTRAN_ENV, created on first use.
    integer function intrinsic_env() result(sc)
        integer :: saved
        if (env_scope == 0) then
            saved = cur_scope
            env_scope = push_scope(0)
            cur_scope = env_scope
            call constant('int8', 1); call constant('int16', 2)
            call constant('int32', 4); call constant('int64', 8)
            call constant('real32', 4); call constant('real64', 8); call constant('real128', 16)
            call constant('input_unit', 5); call constant('output_unit', 6); call constant('error_unit', 0)
            call constant('iostat_end', -1); call constant('iostat_eor', -2)
            cur_scope = saved
        end if
        sc = env_scope
    contains
        subroutine constant(name, value)
            character(*), intent(in) :: name
            integer, intent(in) :: value
            integer :: cid
            cid = add_symbol(name, TY_I4, new_slot(BANK_INT, name, .true., ival=int(value, i8)), .true.)
        end subroutine constant
    end function intrinsic_env

    ! ------------------------------------------------------------ functions
    logical function is_dummy_or_result(name)
        character(*), intent(in) :: name
        integer :: j
        is_dummy_or_result = .false.
        if (cur_proc == 0) return
        if (.not. procs(cur_proc)%is_sub .and. name == procs(cur_proc)%rname) is_dummy_or_result = .true.
        if (allocated(procs(cur_proc)%oname)) then
            do j = 1, procs(cur_proc)%ono
                if (name == procs(cur_proc)%oname(j)%s) is_dummy_or_result = .true.
            end do
        end if
        do j = 1, procs(cur_proc)%nd
            if (name == procs(cur_proc)%dname(j)%s) is_dummy_or_result = .true.
        end do
    end function is_dummy_or_result

    ! Collect the signature of function f: the types and ranks of its dummy
    ! arguments and result, and their storage. Checks the restrictions on
    ! pure functions that concern declarations.
    subroutine declare_function(f, msc)
        integer, intent(in) :: f, msc
        integer :: pid, args, nd, i, j, k, e, s, shape, ty, attrs, dm, spec, sc, a, id, gen_keep
        logical :: use_handle, any_decl
        integer(i8), allocatable :: dlo(:, :)
        character(:), allocatable :: fname, nm, what
        integer :: sdt
        integer, allocatable :: ddt(:)
        type(proc_t), allocatable :: tmp(:)
        integer, allocatable :: pproc(:), pty(:)
        logical, allocatable :: pptr(:)
        call locate(f)
        call declare_dummy_interfaces(f, msc)
        fname = nodes(f)%name
        gen_keep = 0
        id = find_in_scope(msc, fname)
        if (id > 0) then
            if (syms(id)%gen > 0 .and. syms(id)%proc == 0) gen_keep = syms(id)%gen
        end if
        if (id > 0 .and. gen_keep == 0) then
            if (msc == ext_scope) call error('external procedure "'//fname//'" is defined twice')
            if (in_module_scope(msc)) call error('"'//fname//'" is already declared in this module')
            call error('internal procedure "'//fname//'" has the name of an entity of its host, '// &
                       'declared there or made accessible by USE')
        end if
        if (nprocs == size(procs)) then
            allocate (tmp(2*size(procs)))
            tmp(1:nprocs) = procs(1:nprocs)
            call move_alloc(tmp, procs)
        end if
        nprocs = nprocs + 1
        pid = nprocs
        args = nodes(f)%a
        nd = nkids(args)
        procs(pid)%name = fname
        procs(pid)%node = f
        procs(pid)%scope = msc
        procs(pid)%elemental = iand(int(nodes(f)%ival), FN_ELEMENTAL) /= 0
        procs(pid)%is_sub = nodes(f)%op == 1
        procs(pid)%recursive = iand(int(nodes(f)%ival), FN_RECURSIVE) /= 0
        if (procs(pid)%recursive .and. iand(int(nodes(f)%ival), FN_ELEMENTAL) /= 0) &
            call error('ELEMENTAL procedures cannot be RECURSIVE')
        procs(pid)%pure = iand(int(nodes(f)%ival), FN_PURE + FN_ELEMENTAL) /= 0 .and. &
                          iand(int(nodes(f)%ival), FN_IMPURE) == 0
        what = 'function "'//fname//'"'
        if (procs(pid)%is_sub) what = 'subroutine "'//fname//'"'
        procs(pid)%nd = nd
        allocate (procs(pid)%dname(nd), procs(pid)%dty(nd), procs(pid)%drank(nd), procs(pid)%dstore(nd), &
                  procs(pid)%dintent(nd), procs(pid)%dopt(nd), procs(pid)%dpres(nd))
        procs(pid)%dintent = 0
        procs(pid)%dopt = .false.
        procs(pid)%dpres = 0
        allocate (procs(pid)%dalloc(nd), procs(pid)%ddefer(nd), procs(pid)%oclass(nd), procs(pid)%dshape(nd))
        procs(pid)%dshape = 0
        allocate (procs(pid)%dpointer(nd), procs(pid)%dptr_scalar(nd), procs(pid)%dptr_dt(nd), procs(pid)%dcls(nd))
        procs(pid)%dpointer = .false.
        procs(pid)%dptr_scalar = .false.
        procs(pid)%dptr_dt = 0
        procs(pid)%dcls = .false.
        allocate (procs(pid)%dany(nd))
        procs(pid)%dany = .false.
        procs(pid)%dalloc = .false.
        procs(pid)%ddefer = .false.
        procs(pid)%oclass = .false.
        allocate (procs(pid)%pending(16), dlo(MAX_RANK, nd), ddt(nd), pproc(nd), pptr(nd), pty(nd))
        ddt = 0
        pproc = 0
        pptr = .false.
        pty = TY_NONE
        procs(pid)%dty = TY_NONE
        procs(pid)%drank = 0
        dlo = 1
        do i = 1, nd
            procs(pid)%dname(i)%s = nodes(kid(args, i))%name
            do j = 1, i - 1
                if (procs(pid)%dname(j)%s == procs(pid)%dname(i)%s) &
                    call error_at(kid(args, i), 'dummy argument "'//procs(pid)%dname(i)%s//'" is listed twice')
            end do
        end do
        procs(pid)%rname = fname
        if (nodes(f)%b /= 0) procs(pid)%rname = nodes(nodes(f)%b)%name
        if (procs(pid)%is_sub) procs(pid)%rname = ''
        do i = 1, nd
            if (procs(pid)%dname(i)%s == procs(pid)%rname) &
                call error_at(kid(args, i), 'the result "'//procs(pid)%rname//'" cannot also be a dummy argument')
        end do
        ! Dummies described by an interface block: procedures.
        do k = 1, nkids(f)
            s = kid(f, k)
            if (nodes(s)%kind /= N_INTERFACE) cycle
            do i = 1, nkids(s)
                e = kid(s, i)
                if (nodes(e)%kind /= N_NAME .or. nodes(e)%branches <= 0) cycle
                do j = 1, nd
                    if (procs(pid)%dname(j)%s == nodes(e)%name) then
                        pproc(j) = nodes(e)%branches
                        procs(pid)%dty(j) = TY_I8
                    end if
                end do
            end do
        end do
        procs(pid)%rty = TY_NONE
        if (nodes(f)%c == BASE_DERIVED) then
            procs(pid)%rty = TY_DT
            procs(pid)%rdt = find_type(nodes(nodes(f)%d)%name)
            if (procs(pid)%rdt == 0) call error_at(nodes(f)%d, 'unknown type "'//nodes(nodes(f)%d)%name//'"')
        else if (nodes(f)%c == BASE_CHARACTER) then
            procs(pid)%rty = base_type(BASE_CHARACTER, nodes(nodes(f)%d)%a)
            if (iand(int(nodes(nodes(f)%d)%ival), DECL_LEN_STAR) /= 0) &
                call error_at(nodes(f)%d, 'assumed-length (len=*) function results are not supported; '// &
                              'use len=: with ALLOCATABLE, or give a length')
            if (iand(int(nodes(nodes(f)%d)%ival), DECL_LEN_COLON) /= 0) &
                call error_at(nodes(f)%d, 'a result of deferred length (len=:) must be declared ALLOCATABLE '// &
                              'in the body, not in the FUNCTION statement')
            procs(pid)%rlen_node = nodes(nodes(f)%d)%b
        else if (nodes(f)%c /= 0) then
            procs(pid)%rty = base_type(nodes(f)%c, nodes(f)%d)
        end if

        ! A scratch scope holding the function's own PARAMETERs and USEs, which
        ! kind and bound expressions may refer to.
        sc = push_scope(msc)
        cur_scope = sc
        unit_scope = sc
        do k = 1, nkids(f)
            s = kid(f, k)
            select case (nodes(s)%kind)
            case (N_IMPLICIT_NONE)
                scopes(sc)%implicit_none = .true.
                scopes(sc)%none_stated = .true.
            case (N_USE); call import_use(s)
            case (N_DECL)
                if (iand(int(nodes(s)%ival), DECL_PARAMETER) /= 0) call declare(s)
            case (N_DATA, N_TYPEDEF, N_ACCESS, N_INTERFACE); cycle
            case default; exit
            end select
        end do
        do k = 1, nkids(f)
            s = kid(f, k)
            if (nodes(s)%kind == N_IMPLICIT_NONE .or. nodes(s)%kind == N_USE .or. nodes(s)%kind == N_DATA .or. &
                nodes(s)%kind == N_INTERFACE) cycle
            if (nodes(s)%kind /= N_DECL) exit
            attrs = int(nodes(s)%ival)
            if (iand(attrs, DECL_PARAMETER) /= 0) cycle
            call locate(s)
            if (nodes(s)%op == BASE_PROCEDURE) then
                call procedure_dummies(s)
                cycle
            end if
            sdt = 0
            any_decl = .false.
            if (nodes(s)%op == BASE_DERIVED .and. nodes(s)%name == '*') then
                ! CLASS(*): an INTEGER(8) value.
                ty = TY_I8
                any_decl = .true.
            else if (nodes(s)%op == BASE_DERIVED) then
                sdt = find_type(nodes(s)%name)
                ty = TY_DT
            else if (nodes(s)%op == BASE_IMPLICIT) then
                ! Attributes only, as in "intent(in) n": the dummy's implicit type, if allowed.
                ty = TY_NONE
                if (.not. scopes(sc)%implicit_none) ty = implicit_type(nodes(kid(s, 1))%name)
            else
                ty = base_type(nodes(s)%op, nodes(s)%a)
            end if
            do i = 1, nkids(s)
                e = kid(s, i)
                call locate(e)
                nm = nodes(e)%name
                shape = nodes(e)%b
                if (shape == 0) shape = nodes(s)%b
                j = 0
                do a = 1, nd
                    if (procs(pid)%dname(a)%s == nm) j = a
                end do
                if (j > 0 .and. iand(attrs, DECL_EXTERNAL) /= 0) then
                    ! A dummy procedure with an implicit interface (a function of
                    ! type ty, or a subroutine or function of unknown type).
                    if (procs(pid)%dty(j) /= TY_NONE) call error('"'//nm//'" is already declared')
                    if (shape /= 0) call error('a procedure cannot be an array')
                    pproc(j) = implicit_proc()
                    pty(j) = ty
                    if (nodes(s)%op == BASE_IMPLICIT) then
                        pty(j) = TY_NONE
                        if (.not. scopes(sc)%implicit_none .and. called_in(f, nm, .false.)) pty(j) = implicit_type(nm)
                    end if
                    if (ty == TY_DT .or. ty == TY_STR) &
                        call error('dummy functions of derived type or CHARACTER with implicit interfaces are not '// &
                                   'supported yet')
                    procs(pid)%dty(j) = TY_I8
                    cycle
                end if
                if (j > 0) then
                    if (iand(attrs, DECL_INTENT_IN) /= 0) then
                        procs(pid)%dintent(j) = INTENT_IN
                    else if (iand(attrs, DECL_INTENT_OUT) /= 0) then
                        procs(pid)%dintent(j) = INTENT_OUT
                    else if (iand(attrs, DECL_INTENT_INOUT) /= 0) then
                        procs(pid)%dintent(j) = INTENT_INOUT
                    end if
                    if (.not. procs(pid)%is_sub .and. procs(pid)%dintent(j) /= INTENT_IN .and. &
                        procs(pid)%dintent(j) /= 0) &
                        call error('dummy argument "'//nm//'" of '//what//' must be INTENT(IN), '// &
                                   'since a function may not change its arguments')
                    ! Without INTENT, a function argument is INTENT(IN).
                    if (.not. procs(pid)%is_sub .and. procs(pid)%dintent(j) == 0) procs(pid)%dintent(j) = INTENT_IN
                    if (iand(attrs, DECL_OPTIONAL) /= 0) then
                        if (procs(pid)%elemental) call error('OPTIONAL arguments of ELEMENTAL procedures are not supported yet')
                        procs(pid)%dopt(j) = .true.
                    end if
                    if (procs(pid)%dintent(j) == 0 .and. procs(pid)%dalloc(j)) &
                        call error('ALLOCATABLE dummy argument "'//nm//'" of '//what//' needs an INTENT')
                    if (iand(attrs, DECL_POINTER) /= 0) then
                        if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures cannot be pointers')
                        if (sdt /= 0) then
                            if (shape /= 0) call error('arrays of pointers to derived types are not supported yet')
                            if (dtypes(sdt)%heap == 0) call error('pointers to '//dt_name(sdt)//' are not '// &
                                                                  'supported yet, since it has ALLOCATABLE or POINTER components')
                        else
                            procs(pid)%dpointer(j) = .true.
                        end if
                    end if
                    if (iand(attrs, DECL_ALLOCATABLE) /= 0) then
                        if (shape == 0 .and. ty /= TY_STR) call error('ALLOCATABLE scalar arguments are not supported yet')
                        if (shape == 0) call error('ALLOCATABLE CHARACTER scalar arguments are not supported yet')
                        if (procs(pid)%dopt(j)) call error('OPTIONAL ALLOCATABLE arguments are not supported yet')
                        if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures cannot be ALLOCATABLE')
                        procs(pid)%dalloc(j) = .true.
                    end if
                    if (nodes(e)%a /= 0) call error('a dummy argument cannot have an initializer')
                    if (procs(pid)%dty(j) /= TY_NONE) call error('"'//nm//'" is already declared')
                    procs(pid)%dty(j) = ty
                    ddt(j) = sdt
                    procs(pid)%oclass(j) = iand(attrs, DECL_CLASS) /= 0
                    procs(pid)%dany(j) = any_decl
                    if (any_decl .and. shape /= 0) call error('arrays of CLASS(*) are not supported yet')
                    ! A CLASS dummy of a type that cannot be in a heap is passed
                    ! like TYPE(t), without polymorphism.
                    use_handle = iand(attrs, DECL_POINTER) /= 0
                    if (sdt /= 0 .and. iand(attrs, DECL_CLASS) /= 0) use_handle = dtypes(sdt)%heap /= 0
                    if (sdt /= 0 .and. use_handle) then
                        ! A pointer to a derived type, or a polymorphic (CLASS)
                        ! dummy, is passed as its handle.
                        if (dtypes(sdt)%heap == 0) call error(dt_name(sdt)//' cannot be used with POINTER '// &
                                                              'yet, since it has ALLOCATABLE or POINTER components')
                        if (shape /= 0) then
                            ! An array of handles.
                            if (nkids(shape) /= 1) call error('CLASS arrays of rank above 1 are not supported yet')
                            if (.not. is_assumed_shape(shape)) &
                                call error('CLASS dummy arrays with an explicit shape are not supported yet; give "'// &
                                           nm//'" an assumed shape, such as (:)')
                            if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures must be scalars')
                        end if
                        procs(pid)%dty(j) = TY_I8
                        ddt(j) = 0
                        procs(pid)%dptr_dt(j) = sdt
                        procs(pid)%dcls(j) = iand(attrs, DECL_CLASS) /= 0
                    end if
                    if (sdt /= 0 .and. iand(attrs, DECL_OPTIONAL) /= 0) &
                        call error('OPTIONAL arguments of derived type are not supported yet')
                    if (procs(pid)%dpointer(j) .and. shape == 0) then
                        ! A scalar pointer: an array of one element.
                        procs(pid)%drank(j) = 1
                        procs(pid)%dptr_scalar(j) = .true.
                    end if
                    if (procs(pid)%dpointer(j) .and. shape /= 0) then
                        if (.not. is_assumed_shape(shape)) &
                            call error('POINTER dummy array "'//nm//'" must have a deferred shape, such as (:)')
                    end if
                    if (shape /= 0) then
                        procs(pid)%drank(j) = nkids(shape)
                        if (is_assumed_shape(shape)) then
                            do dm = 1, nkids(shape)
                                spec = kid(shape, dm)
                                if (procs(pid)%dalloc(j) .and. nodes(spec)%a /= 0) call error( &
                                    'ALLOCATABLE dummy array "'//nm//'" must have a deferred shape, such as (:)')
                                if (nodes(spec)%a /= 0) dlo(dm, j) = const_int(nodes(spec)%a)
                            end do
                        else
                            ! Explicit shape, as in x(n) or x(0:n), or assumed size, as in x(*).
                            if (procs(pid)%dalloc(j)) call error('ALLOCATABLE dummy array "'//nm// &
                                                                 '" must have a deferred shape, such as (:)')
                            if (sdt /= 0) call error('explicit-shape dummy arrays of derived type are not supported yet')
                            if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures must be scalars')
                            do dm = 1, nkids(shape)
                                spec = kid(shape, dm)
                                if (nodes(spec)%kind == N_RANGE) then
                                    if (nodes(spec)%ival == 1 .and. dm < nkids(shape)) &
                                        call error('only the last bound of "'//nm//'" can be *')
                                    if (nodes(spec)%ival == 0 .and. nodes(spec)%b == 0) call assumed_only()
                                end if
                            end do
                            procs(pid)%dshape(j) = shape
                        end if
                    end if
                else if (nm == procs(pid)%rname) then
                    if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                        call error('INTENT is only for dummy arguments')
                    if (any_decl) call error('CLASS(*) function results are not supported yet')
                    if (iand(attrs, DECL_POINTER) /= 0) call error('pointer function results are not supported yet')
                    if (nodes(e)%a /= 0) call error('a function result cannot have an initializer')
                    if (procs(pid)%rty /= TY_NONE) call error('the type of "'//nm//'" is given twice')
                    procs(pid)%rty = ty
                    procs(pid)%rdt = sdt
                    if (sdt /= 0 .and. shape /= 0) call error('array results of derived type are not supported yet')
                    if (shape /= 0) then
                        procs(pid)%rrank = nkids(shape)
                        procs(pid)%ralloc = iand(attrs, DECL_ALLOCATABLE) /= 0
                        if (.not. procs(pid)%ralloc) procs(pid)%rshape = shape
                    else if (ty == TY_STR) then
                        if (iand(attrs, DECL_LEN_STAR) /= 0) &
                            call error('assumed-length (len=*) function results are not supported; '// &
                                       'use len=: with ALLOCATABLE, or give a length')
                        if (iand(attrs, DECL_LEN_COLON) /= 0) then
                            if (iand(attrs, DECL_ALLOCATABLE) == 0) &
                                call error('a result of deferred length (len=:) must be ALLOCATABLE')
                            procs(pid)%rcdeferred = .true.
                        else if (nodes(s)%c /= 0) then
                            procs(pid)%rlen_node = nodes(s)%c
                        end if
                    else if (iand(attrs, DECL_ALLOCATABLE) /= 0) then
                        call error('ALLOCATABLE scalars are not supported yet')
                    end if
                else if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) then
                    call error('"'//nm//'" is not a dummy argument, so it cannot have INTENT')
                end if
                if (j == 0 .and. iand(attrs, DECL_OPTIONAL) /= 0) &
                    call error('"'//nm//'" is not a dummy argument, so it cannot be OPTIONAL')
            end do
        end do
        ! Dummies without a type that are called (with CALL, or as functions
        ! when typing is implicit): procedures with implicit interfaces.
        do j = 1, nd
            if (procs(pid)%dty(j) /= TY_NONE) cycle
            if (called_in(f, procs(pid)%dname(j)%s, .true.)) then
                pproc(j) = implicit_proc()
                procs(pid)%dty(j) = TY_I8
            else if (.not. scopes(sc)%implicit_none .and. called_in(f, procs(pid)%dname(j)%s, .false.)) then
                pproc(j) = implicit_proc()
                pty(j) = implicit_type(procs(pid)%dname(j)%s)
                procs(pid)%dty(j) = TY_I8
            end if
        end do
        do j = 1, nd
            if (procs(pid)%dty(j) == TY_NONE) then
                if (scopes(sc)%implicit_none) &
                    call error_at(kid(args, j), 'dummy argument "'//procs(pid)%dname(j)%s//'" has no type')
                ! Implicitly typed, without INTENT.
                procs(pid)%dty(j) = implicit_type(procs(pid)%dname(j)%s)
                if (.not. procs(pid)%is_sub) procs(pid)%dintent(j) = INTENT_IN
            end if
        end do
        call locate(f)
        if (procs(pid)%rty == TY_NONE .and. .not. procs(pid)%is_sub) then
            if (scopes(sc)%implicit_none) call error('the result "'//procs(pid)%rname//'" of "'//fname//'" has no type')
            procs(pid)%rty = implicit_type(procs(pid)%rname)
        end if
        if (procs(pid)%elemental) then
            if (any(procs(pid)%drank > 0) .or. procs(pid)%rrank > 0) &
                call error('the arguments and result of ELEMENTAL function "'//fname//'" must be scalars')
            if ((any(ddt > 0) .or. procs(pid)%rdt > 0) .and. .not. procs(pid)%is_sub) &
                call error('ELEMENTAL procedures with arguments of derived type are not supported yet')
        end if
        call expand_dummies(pid, ddt, dlo)
        nd = procs(pid)%nd
        allocate (procs(pid)%dproc(nd), procs(pid)%dprocptr(nd), procs(pid)%dprocty(nd))
        procs(pid)%dproc = 0
        procs(pid)%dprocptr = .false.
        procs(pid)%dprocty = TY_NONE
        do j = 1, procs(pid)%ono
            procs(pid)%dproc(procs(pid)%ofirst(j)) = pproc(j)
            procs(pid)%dprocptr(procs(pid)%ofirst(j)) = pptr(j)
            procs(pid)%dprocty(procs(pid)%ofirst(j)) = pty(j)
        end do
        ! Storage for the arguments and the result.
        do j = 1, nd
            ty = procs(pid)%dty(j)
            if (procs(pid)%drank(j) == 0) then
                procs(pid)%dstore(j) = new_slot(bank_of(ty), procs(pid)%dname(j)%s, .false.)
            else
                a = new_array(procs(pid)%dname(j)%s, procs(pid)%drank(j))
                call set_array_type(a, ty)
                prog%arrays(a)%lo(1:procs(pid)%drank(j)) = dlo(1:procs(pid)%drank(j), j)
                procs(pid)%dstore(j) = a
            end if
            if (procs(pid)%dopt(j)) then
                procs(pid)%dpres(j) = new_slot(BANK_LOGICAL, '', .false.)
                if (procs(pid)%drank(j) == 0) then
                    call add_optional(bank_of(ty), procs(pid)%dstore(j), procs(pid)%dpres(j))
                else
                    call add_optional(0, procs(pid)%dstore(j), procs(pid)%dpres(j))
                end if
            end if
        end do
        ty = procs(pid)%rty
        if (procs(pid)%is_sub) then
            procs(pid)%rstore = 0
        else if (ty == TY_DT) then
            ! The result's leaves; arrays are allocated on entry.
            procs(pid)%rstore = 0
            allocate (procs(pid)%rl_store(dtypes(procs(pid)%rdt)%nleaf))
            do j = 1, dtypes(procs(pid)%rdt)%nleaf
                procs(pid)%rl_store(j) = leaf_storage(procs(pid)%rname//'%'//dtypes(procs(pid)%rdt)%leaves(j)%path, &
                                                      dtypes(procs(pid)%rdt)%leaves(j))
            end do
        else if (procs(pid)%rrank == 0) then
            procs(pid)%rstore = new_slot(bank_of(ty), procs(pid)%rname, .false.)
            if (ty == TY_STR .and. .not. procs(pid)%rcdeferred .and. procs(pid)%rlen_node == 0) &
                prog%cinit(procs(pid)%rstore)%s = ' '
        else
            a = new_array(procs(pid)%rname, procs(pid)%rrank)
            call set_array_type(a, ty)
            prog%arrays(a)%is_allocatable = procs(pid)%ralloc
            procs(pid)%rstore = a
        end if
        ! The storage that callers bind to.
        procs(pid)%xstore = procs(pid)%dstore
        procs(pid)%xpres = procs(pid)%dpres
        procs(pid)%xrstore = procs(pid)%rstore
        if (allocated(procs(pid)%rl_store)) procs(pid)%xrl = procs(pid)%rl_store
        cur_scope = msc
        unit_scope = msc
        if (gen_keep > 0) then
            ! The procedure shares its name with a generic interface.
            id = find_in_scope(msc, fname)
            syms(id)%ty = procs(pid)%rty
        else
            id = add_symbol(fname, procs(pid)%rty, 0, .false.)
        end if
        syms(id)%proc = pid
        syms(id)%rank = procs(pid)%rrank
    contains
        subroutine assumed_only()
            call error('the bounds of dummy array "'//nm//'" must all be assumed, as in '//nm// &
                       '(:), or all given, as in '//nm//'(n) or '//nm//'(*)')
        end subroutine assumed_only

        ! PROCEDURE(iface) declarations of dummies.
        subroutine procedure_dummies(d)
            integer, intent(in) :: d
            integer :: ii, jj, ee, ipid, at
            at = int(nodes(d)%ival)
            do ii = 1, nkids(d)
                ee = kid(d, ii)
                call locate(ee)
                jj = 0
                do a = 1, nd
                    if (procs(pid)%dname(a)%s == nodes(ee)%name) jj = a
                end do
                if (jj == 0) then
                    if (nodes(ee)%name == procs(pid)%rname) &
                        call error('procedure pointer results are not supported yet')
                    cycle
                end if
                if (procs(pid)%dty(jj) /= TY_NONE) call error('"'//nodes(ee)%name//'" is already declared')
                ipid = interface_proc(nodes(d)%name)
                if (iand(at, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0 .and. &
                    iand(at, DECL_POINTER) == 0) &
                    call error('dummy procedure "'//nodes(ee)%name//'" cannot have INTENT, unless it is a POINTER')
                if (nodes(ee)%b /= 0 .or. nodes(d)%b /= 0) call error('a procedure cannot be an array')
                if (procs(pid)%elemental) call error('ELEMENTAL procedures cannot have dummy procedures')
                pproc(jj) = ipid
                pptr(jj) = iand(at, DECL_POINTER) /= 0
                procs(pid)%dty(jj) = TY_I8
                if (iand(at, DECL_OPTIONAL) /= 0) procs(pid)%dopt(jj) = .true.
                if (iand(at, DECL_INTENT_IN) /= 0) procs(pid)%dintent(jj) = INTENT_IN
                if (iand(at, DECL_INTENT_OUT) /= 0) procs(pid)%dintent(jj) = INTENT_OUT
                if (iand(at, DECL_INTENT_INOUT) /= 0) procs(pid)%dintent(jj) = INTENT_INOUT
                if (.not. procs(pid)%is_sub .and. procs(pid)%dintent(jj) == 0) procs(pid)%dintent(jj) = INTENT_IN
            end do
        end subroutine procedure_dummies
    end subroutine declare_function

    ! The procedure whose interface PROCEDURE(name) gives.
    integer function interface_proc(name) result(ipid)
        character(*), intent(in) :: name
        integer :: id
        if (len(name) == 0) call error('PROCEDURE() without an interface is not supported yet')
        id = lookup(name)
        ipid = 0
        if (id > 0) ipid = syms(id)%proc
        if (ipid == 0) call error('"'//name//'" is not an interface or a procedure with an explicit interface')
    end function interface_proc

    ! A procedure node without a body: name, subroutine or function, its
    ! dummies (names x1, x2, ...) declared by type ty(k), derived type
    ! dt(k) and rank r(k), and its result type rty (for a function).
    recursive integer function made_proc(name, is_sub, ty, dt, r, rty) result(pid)
        character(*), intent(in) :: name
        logical, intent(in) :: is_sub
        integer, intent(in) :: ty(:), dt(:), r(:), rty
        integer :: f, args, k, nm, saved, usaved, sc
        f = new_node(N_FUNCTION, at_line, at_col)
        nodes(f)%name = name
        if (is_sub) nodes(f)%op = 1
        args = new_node(N_ARGLIST, at_line, at_col)
        nodes(f)%a = args
        do k = 1, size(ty)
            nm = new_node(N_NAME, at_line, at_col)
            nodes(nm)%name = 'x'//int_str(int(k, i8))
            call add_kid(args, nm)
            call add_kid(f, made_decl('x'//int_str(int(k, i8)), ty(k), dt(k), r(k)))
        end do
        if (.not. is_sub) call add_kid(f, made_decl(name, rty, 0, 0))
        saved = cur_scope
        usaved = unit_scope
        sc = push_scope(saved)
        call declare_function(f, sc)
        pid = nprocs
        procs(pid)%abstract_iface = .true.
        cur_scope = saved
        unit_scope = usaved
    contains
        integer function made_decl(ename, ety, edt, er) result(d)
            character(*), intent(in) :: ename
            integer, intent(in) :: ety, edt, er
            integer :: e, kn, sh, dm, rg
            d = new_node(N_DECL, at_line, at_col)
            kn = 0
            select case (ety)
            case (TY_I4, TY_I8)
                nodes(d)%op = BASE_INTEGER
                kn = merge(4, 8, ety == TY_I4)
            case (TY_R4, TY_R8)
                nodes(d)%op = BASE_REAL
                kn = merge(4, 8, ety == TY_R4)
            case (TY_C4, TY_C8)
                nodes(d)%op = BASE_COMPLEX
                kn = merge(4, 8, ety == TY_C4)
            case (TY_L)
                nodes(d)%op = BASE_LOGICAL
            case (TY_STR)
                nodes(d)%op = BASE_CHARACTER
                nodes(d)%ival = DECL_LEN_STAR
            case (TY_DT)
                nodes(d)%op = BASE_DERIVED
                nodes(d)%name = dtypes(edt)%name
            case default
                call error('this argument cannot be passed through an implicit interface')
            end select
            if (kn /= 0) then
                nodes(d)%a = new_node(N_INT, at_line, at_col)
                nodes(nodes(d)%a)%name = int_str(int(kn, i8))
                nodes(nodes(d)%a)%ival = kn
            end if
            e = new_node(N_ENTITY, at_line, at_col)
            nodes(e)%name = ename
            if (er > 0) then
                sh = new_node(N_SHAPE, at_line, at_col)
                do dm = 1, er
                    rg = new_node(N_RANGE, at_line, at_col)
                    call add_kid(sh, rg)
                end do
                nodes(e)%b = sh
            end if
            call add_kid(d, e)
        end function made_decl
    end function made_proc

    ! The placeholder interface of dummy procedures with implicit interfaces.
    recursive integer function implicit_proc() result(pid)
        integer, allocatable :: none(:)
        integer :: keep_l, keep_c
        if (implicit_pid == 0) then
            allocate (none(0))
            keep_l = at_line
            keep_c = at_col
            implicit_pid = made_proc('$implicit', .true., none, none, none, TY_NONE)
            procs(implicit_pid)%implicit_iface = .true.
            at_line = keep_l
            at_col = keep_c
        end if
        pid = implicit_pid
    end function implicit_proc

    ! Whether name is called in the statements of procedure f: with CALL
    ! (calls), or as a function (otherwise).
    recursive logical function called_in(f, name, calls) result(yes)
        integer, intent(in) :: f
        character(*), intent(in) :: name
        logical, intent(in) :: calls
        logical, allocatable :: seen(:)
        allocate (seen(size(nodes)))
        seen = .false.
        yes = walk(f)
    contains
        recursive logical function walk(n) result(found)
            integer, intent(in) :: n
            integer :: i
            found = .false.
            ! (Some fields hold numbers, not nodes; each node is seen once.)
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            if (calls) then
                if (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a == 0 .and. nodes(n)%name == name) found = .true.
            else
                if (nodes(n)%kind == N_CALL .and. nodes(n)%name == name .and. nkids(n) > 0) found = .true.
            end if
            if (found) return
            if (nodes(n)%kind == N_DECL .or. nodes(n)%kind == N_ARGLIST) return
            if (walk(nodes(n)%a)) found = .true.
            if (.not. found .and. walk(nodes(n)%b)) found = .true.
            if (.not. found .and. walk(nodes(n)%c)) found = .true.
            if (.not. found .and. walk(nodes(n)%d)) found = .true.
            do i = 1, nkids(n)
                if (found) exit
                if (walk(kid(n, i))) found = .true.
            end do
        end function walk
    end function called_in

    ! A call n (function or CALL) through dummy procedure id with an implicit
    ! interface: an interface is made from its arguments, and n becomes a
    ! call of it through the dummy's value.
    recursive subroutine implicit_call(n, id)
        integer, intent(in) :: n, id
        integer :: k, a, sdt, ipid, i, v
        integer, allocatable :: ty(:), dt(:), r(:)
        character(:), allocatable :: key, what
        logical :: is_sub
        type(name_t), allocatable :: ktmp(:)
        integer, allocatable :: itmp(:)
        call locate(n)
        is_sub = nodes(n)%kind == N_CALL_STMT
        what = 'dummy procedure "'//syms(id)%name//'"'
        if (.not. is_sub .and. syms(id)%ty == TY_NONE) &
            call error('"'//syms(id)%name//'" is used as a function, but it has no type; declare it, as in '// &
                       'real, external :: '//syms(id)%name)
        if (is_sub .and. syms(id)%ty /= TY_NONE) &
            call error('"'//syms(id)%name//'" is declared as a function; use it in an expression, not with CALL')
        allocate (ty(nkids(n)), dt(nkids(n)), r(nkids(n)))
        key = merge('S', 'F', is_sub)//int_str(int(syms(id)%ty, i8))//':'//syms(id)%name
        do k = 1, nkids(n)
            a = kid(n, k)
            if (nodes(a)%kind == N_KWARG) call error_at(a, 'keyword arguments need an explicit interface')
            if (nodes(a)%kind == N_NAME) then
                i = lookup(nodes(a)%name)
                if (i > 0) then
                    if (syms(i)%proc > 0 .or. syms(i)%pslot > 0) &
                        call error_at(a, 'passing a procedure through an implicit interface is not supported yet')
                end if
            end if
            dt(k) = 0
            if (is_struct(a, sdt)) then
                ty(k) = TY_DT
                dt(k) = sdt
            else
                ty(k) = value_type(a)
            end if
            r(k) = rank_of(a)
            key = key//','//int_str(int(ty(k), i8))//'/'//int_str(int(dt(k), i8))//'/'//int_str(int(r(k), i8))
        end do
        ipid = 0
        if (allocated(made_keys)) then
            do i = 1, size(made_keys)
                if (made_keys(i)%s == key) ipid = made_pids(i)
            end do
        else
            allocate (made_keys(0), made_pids(0))
        end if
        if (ipid == 0) then
            ipid = made_proc('$ifc'//int_str(int(size(made_keys) + 1, i8)), is_sub, ty, dt, r, syms(id)%ty)
            procs(ipid)%made_iface = .true.
            procs(ipid)%rname = syms(id)%name
            ktmp = [made_keys, name_t(key)]
            call move_alloc(ktmp, made_keys)
            itmp = [made_pids, ipid]
            call move_alloc(itmp, made_pids)
            call locate(n)
        end if
        v = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
        nodes(v)%name = syms(id)%name//'$pv'
        nodes(n)%name = proc_alias(ipid)
        nodes(n)%c = v
        nodes(n)%branches = -5
        if (len(what) < 0) continue
    end subroutine implicit_call

    ! The interface blocks of procedure f that describe its dummy procedures:
    ! each becomes a procedure without a body (in a scope of its own), and
    ! its node is marked with it, so that it is not taken as describing an
    ! external procedure.
    recursive subroutine declare_dummy_interfaces(f, msc)
        integer, intent(in) :: f, msc
        integer :: k, s, i, e, j, args, sc, saved, usaved
        logical :: is_dummy
        args = nodes(f)%a
        do k = 1, nkids(f)
            s = kid(f, k)
            if (nodes(s)%kind /= N_INTERFACE) cycle
            if (nodes(s)%op == 1 .or. nodes(s)%name /= '') cycle
            do i = 1, nkids(s)
                e = kid(s, i)
                if (nodes(e)%kind /= N_FUNCTION) cycle
                is_dummy = .false.
                do j = 1, nkids(args)
                    if (nodes(kid(args, j))%name == nodes(e)%name) is_dummy = .true.
                end do
                if (.not. is_dummy) cycle
                saved = cur_scope
                usaved = unit_scope
                sc = push_scope(msc)
                call declare_function(e, sc)
                procs(nprocs)%abstract_iface = .true.
                cur_scope = saved
                unit_scope = usaved
                nodes(e)%kind = N_NAME
                nodes(e)%branches = nprocs
            end do
        end do
    end subroutine declare_dummy_interfaces

    ! Whether the interfaces of procedures a and b agree (arguments and result).
    logical function same_interface(a, b) result(yes)
        integer, intent(in) :: a, b
        integer :: i
        ! An implicit interface agrees with any procedure.
        yes = .true.
        if (procs(a)%implicit_iface .or. procs(b)%implicit_iface) return
        yes = .false.
        if (procs(a)%is_sub .neqv. procs(b)%is_sub) return
        if (procs(a)%nd /= procs(b)%nd) return
        do i = 1, procs(a)%nd
            if (procs(a)%dty(i) /= procs(b)%dty(i) .or. procs(a)%drank(i) /= procs(b)%drank(i)) return
            if (procs(a)%dproc(i) /= 0 .neqv. procs(b)%dproc(i) /= 0) return
        end do
        if (.not. procs(a)%is_sub) then
            if (procs(a)%rty /= procs(b)%rty .or. procs(a)%rrank /= procs(b)%rrank) return
            if (procs(a)%rty == TY_DT .and. procs(a)%rdt /= procs(b)%rdt) return
        end if
        yes = .true.
    end function same_interface

    ! The table of interface pid, for calls through dummies and pointers.
    integer function ptab_of(pid) result(t)
        integer, intent(in) :: pid
        integer, allocatable :: tmp(:)
        do t = 1, nptab
            if (ptab_iface(t) == pid) return
        end do
        if (.not. allocated(ptab_iface)) allocate (ptab_iface(8))
        if (nptab == size(ptab_iface)) then
            allocate (tmp(2*nptab))
            tmp(1:nptab) = ptab_iface(1:nptab)
            call move_alloc(tmp, ptab_iface)
        end if
        nptab = nptab + 1
        ptab_iface(nptab) = pid
        t = nptab
    end function ptab_of

    ! Procedure pid may be called through dummies and pointers.
    subroutine add_ptarget(pid)
        integer, intent(in) :: pid
        integer, allocatable :: tmp(:)
        if (nptarget > 0) then
            if (any(ptargets(1:nptarget) == pid)) return
        end if
        if (.not. allocated(ptargets)) allocate (ptargets(8))
        if (nptarget == size(ptargets)) then
            allocate (tmp(2*nptarget))
            tmp(1:nptarget) = ptargets(1:nptarget)
            call move_alloc(tmp, ptargets)
        end if
        nptarget = nptarget + 1
        ptargets(nptarget) = pid
    end subroutine add_ptarget

    ! The value of procedure k (a name, a procedure dummy or pointer, or
    ! null()) given where the interface of ipid is expected: a node of the
    ! procedure's number (or of the variable holding it).
    recursive integer function proc_value(k, ipid, what) result(v)
        integer, intent(in) :: k, ipid
        character(*), intent(in) :: what
        integer :: id, t
        call locate(k)
        if (nodes(k)%kind == N_CALL .and. nodes(k)%name == 'null' .and. nkids(k) == 0) then
            v = i8_value(0)
            return
        end if
        if (nodes(k)%kind /= N_NAME) call error(what//' must be a procedure')
        id = lookup(nodes(k)%name)
        if (id == 0) call error('"'//nodes(k)%name//'" is not declared')
        if (syms(id)%pslot > 0) then
            if (.not. same_interface(syms(id)%proc, ipid)) &
                call error('the interface of "'//nodes(k)%name//'" does not match that of '//what)
            v = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
            nodes(v)%name = nodes(k)%name//'$pv'
            return
        end if
        if (syms(id)%gen > 0 .and. syms(id)%proc == 0) &
            call error('generic "'//nodes(k)%name//'" cannot be passed as a procedure; pass a specific one')
        t = syms(id)%proc
        if (t == 0) call error(what//' must be a procedure, not "'//nodes(k)%name//'"')
        if (procs(t)%abstract_iface) call error('"'//nodes(k)%name//'" is an interface, not a procedure')
        if (procs(t)%elemental .and. .not. procs(ipid)%elemental) then
            if (.not. same_interface(t, ipid)) continue
        end if
        if (.not. same_interface(t, ipid)) &
            call error('the interface of "'//nodes(k)%name//'" does not match that of '//what)
        call add_ptarget(t)
        v = i8_value(t)
    contains
        ! A hidden INTEGER(8) variable holding n.
        integer function i8_value(nv) result(r)
            integer, intent(in) :: nv
            integer :: hid, pc
            type(val_t) :: c
            hid = hidden_handle()
            c = constant_int(int(nv, i8), TY_I8)
            pc = emit(OP_MOVI, syms(hid)%slot, c%slot, 0, 0, 0, at_line, at_col)
            r = name_node_of(hid)
        end function i8_value
    end function proc_value

    ! PROCEDURE(iface), POINTER :: names [=> null()]: procedure pointers.
    subroutine declare_procvar(s)
        integer, intent(in) :: s
        integer :: i, e, ipid, attrs, slot, id, k, pc
        attrs = int(nodes(s)%ival)
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            if (is_dummy_or_result(nodes(e)%name)) cycle
            if (iand(attrs, DECL_POINTER) == 0) &
                call error('PROCEDURE(...) declares procedure pointers and dummy procedures here; "'// &
                           nodes(e)%name//'" needs the POINTER attribute')
            if (nodes(e)%b /= 0 .or. nodes(s)%b /= 0) call error('a procedure pointer cannot be an array')
            if (find_in_scope(cur_scope, nodes(e)%name) > 0) call error('"'//nodes(e)%name//'" is already declared')
            ipid = interface_proc(nodes(s)%name)
            if (nodes(e)%a /= 0) then
                slot = new_slot(BANK_INT, nodes(e)%name, .true., ival=0_i8)
                if (cur_proc > 0 .and. iand(attrs, DECL_SAVE) == 0) &
                    pc = emit(OP_MOVI, slot, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, at_line, at_col)
            else
                slot = new_slot(BANK_INT, nodes(e)%name, .false.)
                if (cur_proc > 0 .and. iand(attrs, DECL_SAVE) == 0) &
                    pc = emit(OP_UNDEF, 0, slot, BANK_INT, 0, 0, at_line, at_col)
            end if
            id = add_symbol(nodes(e)%name, procs(ipid)%rty, 0, .false.)
            syms(id)%proc = ipid
            syms(id)%pslot = slot
            syms(id)%rank = procs(ipid)%rrank
            syms(id)%is_pointer = .true.
            k = add_symbol(nodes(e)%name//'$pv', TY_I8, slot, .false.)
            call set_access(nodes(e)%name, attrs)
            call set_protected(nodes(e)%name, attrs)
        end do
    end subroutine declare_procvar

    ! Whether a shape is assumed, as (:, :) or (0:).
    logical function is_assumed_shape(shape) result(yes)
        integer, intent(in) :: shape
        integer :: dm, spec
        yes = .true.
        do dm = 1, nkids(shape)
            spec = kid(shape, dm)
            if (nodes(spec)%kind /= N_RANGE) then
                yes = .false.
            else if (nodes(spec)%b /= 0 .or. nodes(spec)%c /= 0 .or. nodes(spec)%ival /= 0) then
                yes = .false.
            end if
        end do
    end function is_assumed_shape

    ! Replace the dummies of pid by expanded ones: a derived-type dummy
    ! becomes one dummy per leaf, named p%x. The dummies as declared are kept
    ! for matching actual arguments.
    subroutine expand_dummies(pid, ddt, dlo)
        integer, intent(in) :: pid
        integer, intent(in) :: ddt(:)
        integer(i8), intent(inout), allocatable :: dlo(:, :)
        integer :: no, ne, j, m, k, dt, r
        type(name_t), allocatable :: nname(:)
        integer, allocatable :: nty(:), nrank(:), nintent(:), npres(:), nstore(:)
        logical, allocatable :: nopt(:), nalloc(:), ndefer(:), npointer(:), nptrs(:), ncls(:), nany(:)
        integer, allocatable :: nshape(:), nptrdt(:)
        integer(i8), allocatable :: nlo(:, :)
        no = procs(pid)%nd
        procs(pid)%ono = no
        allocate (procs(pid)%oname(no), procs(pid)%odt(no), procs(pid)%orank(no), procs(pid)%ointent(no), &
                  procs(pid)%ofirst(no))
        ne = 0
        do j = 1, no
            procs(pid)%oname(j)%s = procs(pid)%dname(j)%s
            procs(pid)%odt(j) = ddt(j)
            procs(pid)%orank(j) = procs(pid)%drank(j)
            procs(pid)%ointent(j) = procs(pid)%dintent(j)
            procs(pid)%ofirst(j) = ne + 1
            if (ddt(j) == 0) then
                ne = ne + 1
            else
                ne = ne + dtypes(ddt(j))%nleaf
            end if
        end do
        allocate (nname(ne), nty(ne), nrank(ne), nintent(ne), npres(ne), nstore(ne), nopt(ne), nlo(MAX_RANK, ne), &
                  nalloc(ne), ndefer(ne), nshape(ne), npointer(ne), nptrs(ne), nptrdt(ne), ncls(ne), nany(ne))
        nany = .false.
        nshape = 0
        nptrdt = 0
        ncls = .false.
        npointer = .false.
        nptrs = .false.
        nlo = 1
        k = 0
        do j = 1, no
            dt = ddt(j)
            if (dt == 0) then
                k = k + 1
                nname(k)%s = procs(pid)%dname(j)%s
                nty(k) = procs(pid)%dty(j)
                nrank(k) = procs(pid)%drank(j)
                nintent(k) = procs(pid)%dintent(j)
                nopt(k) = procs(pid)%dopt(j)
                nalloc(k) = procs(pid)%dalloc(j)
                ndefer(k) = procs(pid)%ddefer(j)
                nshape(k) = procs(pid)%dshape(j)
                npointer(k) = procs(pid)%dpointer(j)
                nptrs(k) = procs(pid)%dptr_scalar(j)
                nptrdt(k) = procs(pid)%dptr_dt(j)
                ncls(k) = procs(pid)%dcls(j)
                nany(k) = procs(pid)%dany(j)
                nlo(:, k) = dlo(:, j)
            else
                do m = 1, dtypes(dt)%nleaf
                    k = k + 1
                    r = dtypes(dt)%leaves(m)%rank
                    nname(k)%s = procs(pid)%dname(j)%s//'%'//dtypes(dt)%leaves(m)%path
                    nty(k) = dtypes(dt)%leaves(m)%ty
                    nrank(k) = r + procs(pid)%drank(j)
                    if (nrank(k) > MAX_RANK) call error('argument "'//nname(k)%s//'" would have too many dimensions')
                    nintent(k) = procs(pid)%dintent(j)
                    nopt(k) = .false.
                    nalloc(k) = dtypes(dt)%leaves(m)%alloc
                    ndefer(k) = dtypes(dt)%leaves(m)%deferred
                    npointer(k) = dtypes(dt)%leaves(m)%pointer
                    nptrs(k) = dtypes(dt)%leaves(m)%ptr_scalar
                    nptrdt(k) = dtypes(dt)%leaves(m)%ptr_dt
                    nlo(1:r, k) = dtypes(dt)%leaves(m)%lo(1:r)
                    nlo(r + 1:nrank(k), k) = dlo(1:procs(pid)%drank(j), j)
                end do
            end if
        end do
        npres = 0
        nstore = 0
        call move_alloc(nname, procs(pid)%dname)
        call move_alloc(nty, procs(pid)%dty)
        call move_alloc(nrank, procs(pid)%drank)
        call move_alloc(nintent, procs(pid)%dintent)
        call move_alloc(npres, procs(pid)%dpres)
        call move_alloc(nstore, procs(pid)%dstore)
        call move_alloc(nopt, procs(pid)%dopt)
        call move_alloc(nalloc, procs(pid)%dalloc)
        call move_alloc(ndefer, procs(pid)%ddefer)
        call move_alloc(nshape, procs(pid)%dshape)
        call move_alloc(npointer, procs(pid)%dpointer)
        call move_alloc(nptrs, procs(pid)%dptr_scalar)
        call move_alloc(nptrdt, procs(pid)%dptr_dt)
        call move_alloc(ncls, procs(pid)%dcls)
        call move_alloc(nany, procs(pid)%dany)
        call move_alloc(nlo, dlo)
        procs(pid)%nd = ne
    end subroutine expand_dummies

    ! Storage for a leaf of a function result: a slot, or an array allocated on entry.
    integer function leaf_storage(full, lf) result(st)
        character(*), intent(in) :: full
        type(leaf_t), intent(in) :: lf
        if (lf%rank == 0) then
            if (lf%ty == TY_STR) then
                st = new_slot(BANK_CHAR, full, .false., sval=repeat(' ', max(lf%clen, 0)))
            else
                st = new_slot(bank_of(lf%ty), full, .false.)
            end if
        else
            st = new_array(full, lf%rank)
            call set_array_type(st, lf%ty)
            if (lf%ty == TY_STR) prog%arrays(st)%clen = lf%clen
        end if
    end function leaf_storage

    ! Matched actual arguments of a call of pid, expanded like its dummies:
    ! a structure argument gives a reference to each of its leaves.
    ! Structure k of type dt copied into a new object, for a CLASS dummy: the
    ! node of its handle. It is copied back (if back and k is a variable) and
    ! freed after the call.
    recursive integer function heap_copy(k, dt, back) result(h)
        integer, intent(in) :: k, dt
        logical, intent(in) :: back
        integer :: hid
        if (dtypes(dt)%heap == 0) call error(dt_name(dt)//' cannot be passed to a CLASS dummy yet, since it has '// &
                                             'ALLOCATABLE or POINTER components')
        hid = hidden_handle()
        call new_object(hid, dt)
        call emit_assignment(heap_element(dt, name_node_of(hid)), k)
        if (ncopyback == size(copybacks)) call error('too many structures are passed to CLASS dummies at once')
        ncopyback = ncopyback + 1
        copybacks(ncopyback)%hsym = hid
        copybacks(ncopyback)%actual = k
        copybacks(ncopyback)%dt = dt
        copybacks(ncopyback)%back = back .and. struct_variable(k)
        h = name_node_of(hid)
    end function heap_copy

    ! Value k passed to a CLASS(*) dummy: the node of a CLASS(*) copy of it,
    ! copied back (if back and k is a variable) and freed after the call.
    recursive integer function any_copy(k, back) result(h)
        integer, intent(in) :: k
        logical, intent(in) :: back
        integer :: hid, row, w
        hid = any_value(k, row, w)
        if (ncopyback == size(copybacks)) call error('too many values are passed to CLASS(*) dummies at once')
        ncopyback = ncopyback + 1
        copybacks(ncopyback)%hsym = hid
        copybacks(ncopyback)%actual = k
        copybacks(ncopyback)%dt = w
        copybacks(ncopyback)%any = .true.
        copybacks(ncopyback)%row = row
        copybacks(ncopyback)%back = back .and. w /= 0 .and. definable_actual(k)
        if (back .and. w /= 0 .and. is_struct(k, w)) copybacks(ncopyback)%back = struct_variable(k)
        h = name_node_of(hid)
    end function any_copy

    ! After a call: copy back and free the objects made by heap_copy since mark.
    recursive subroutine finish_copies(mark)
        integer, intent(in) :: mark
        integer :: i, pc
        do i = ncopyback, mark + 1, -1
            if (copybacks(i)%arr) then
                call finish_array_copy(copybacks(i))
                cycle
            end if
            if (copybacks(i)%any) then
                if (copybacks(i)%back) then
                    if (any(wrapper == copybacks(i)%dt)) then
                        call emit_assignment(copybacks(i)%actual, &
                                             wrapper_value(copybacks(i)%dt, name_node_of(copybacks(i)%row)))
                    else
                        call emit_assignment(copybacks(i)%actual, &
                                             heap_element(copybacks(i)%dt, name_node_of(copybacks(i)%row)))
                    end if
                end if
                pc = emit(OP_ANY_FREE, 0, syms(copybacks(i)%hsym)%slot, 0, 0, 0, at_line, at_col)
                cycle
            end if
            if (copybacks(i)%back) call emit_assignment(copybacks(i)%actual, &
                                                        heap_element(copybacks(i)%dt, name_node_of(copybacks(i)%hsym)))
            pc = emit(OP_HFREE, 0, dtypes(copybacks(i)%dt)%root, syms(copybacks(i)%hsym)%slot, 0, 0, at_line, at_col)
        end do
        ncopyback = mark
    end subroutine finish_copies

    ! Whether structure designator k is a variable (not a constructor or result).
    logical function struct_variable(k) result(yes)
        integer, intent(in) :: k
        integer :: id
        yes = .true.
        if (nodes(k)%kind == N_NAME .or. nodes(k)%kind == N_CALL) then
            id = lookup(nodes(k)%name)
            if (id > 0) then
                yes = .not. (syms(id)%is_type .or. syms(id)%proc > 0 .or. syms(id)%intent_in)
            end if
        end if
    end function struct_variable

    recursive subroutine expand_actuals(n, pid, actual)
        integer, intent(in) :: n, pid
        integer, intent(out) :: actual(:)
        integer :: no, j, m, k, dt, e
        integer, allocatable :: oact(:)
        character(len=63), allocatable :: on(:)
        type(sref_t) :: sr
        character(:), allocatable :: what
        no = procs(pid)%ono
        allocate (oact(no), on(no))
        do j = 1, no
            on(j) = procs(pid)%oname(j)%s
        end do
        call match_args(n, on, oact, user=.true.)
        actual = 0
        what = trim(merge('subroutine', 'function  ', procs(pid)%is_sub))
        do j = 1, no
            if (procs(pid)%odt(j) == 0) then
                actual(procs(pid)%ofirst(j)) = oact(j)
                e = procs(pid)%ofirst(j)
                if (procs(pid)%dproc(e) > 0 .and. oact(j) /= 0) then
                    ! A dummy procedure: the number of the procedure.
                    actual(e) = proc_value(oact(j), procs(pid)%dproc(e), 'argument "'//procs(pid)%oname(j)%s// &
                                           '" of "'//procs(pid)%name//'"')
                    if (procs(pid)%dprocptr(e) .and. procs(pid)%dintent(e) /= INTENT_IN) then
                        if (nodes(actual(e))%kind /= N_NAME) &
                            call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                       '" must be a procedure pointer')
                    end if
                    cycle
                end if
                if (procs(pid)%dany(e) .and. oact(j) /= 0) then
                    if (.not. is_any_node(oact(j))) actual(e) = any_copy(oact(j), procs(pid)%dintent(e) /= INTENT_IN)
                    cycle
                end if
                if (procs(pid)%dptr_dt(e) > 0 .and. oact(j) /= 0 .and. procs(pid)%drank(e) > 0) then
                    ! A CLASS array dummy: an array of handles.
                    call locate(oact(j))
                    dt = class_array_dt(oact(j))
                    if (dt /= 0) then
                        actual(e) = oact(j)
                    else if (procs(pid)%dalloc(e)) then
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be an ALLOCATABLE CLASS array')
                    else if (nodes(oact(j))%kind == N_NAME .and. is_struct(oact(j), dt) .and. &
                             rank_of(oact(j)) == 1) then
                        if (dtypes(dt)%heap == 0) call error(dt_name(dt)//' cannot be passed to a CLASS dummy '// &
                                                             'array yet, since it has ALLOCATABLE or POINTER components')
                        actual(e) = -1
                    else
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be an array of '//dt_name(procs(pid)%dptr_dt(e)))
                    end if
                    if (.not. extends_type(dt, procs(pid)%dptr_dt(e))) &
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be of '//dt_name(procs(pid)%dptr_dt(e))//' or an extension of it, not '// &
                                   dt_name(dt))
                    if (actual(e) == -1) actual(e) = array_heap_copy(oact(j), dt, procs(pid)%dintent(e) /= INTENT_IN)
                    cycle
                end if
                if (procs(pid)%dptr_dt(e) > 0 .and. oact(j) /= 0) then
                    ! A pointer to a derived type, or a CLASS dummy: a handle.
                    k = dt_handle(oact(j), dt)
                    call locate(oact(j))
                    if (k == 0 .and. procs(pid)%dcls(e)) then
                        if (.not. is_struct(oact(j), dt)) call error('argument "'//procs(pid)%oname(j)%s//'" of "'// &
                                                                     procs(pid)%name//'" must be of '// &
                                                                     dt_name(procs(pid)%dptr_dt(e)))
                        k = heap_copy(oact(j), dt, procs(pid)%dintent(e) /= INTENT_IN)
                    end if
                    if (k == 0) call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                           '" is a pointer to '//dt_name(procs(pid)%dptr_dt(e))// &
                                           ', so it must be such a pointer')
                    if (procs(pid)%dcls(e)) then
                        if (.not. extends_type(dt, procs(pid)%dptr_dt(e))) &
                            call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                       '" must be of '//dt_name(procs(pid)%dptr_dt(e))//' or an extension of it, not '// &
                                       dt_name(dt))
                    else if (dt /= procs(pid)%dptr_dt(e)) then
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be a pointer to '//dt_name(procs(pid)%dptr_dt(e)))
                    end if
                    actual(e) = k
                end if
                cycle
            end if
            k = oact(j)
            if (k == 0) call error_at(n, what//' "'//procs(pid)%name//'" requires the argument "'// &
                                      procs(pid)%oname(j)%s//'"')
            call locate(k)
            if (.not. is_struct(k, dt)) call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                                   '" must be '//dt_name(procs(pid)%odt(j)))
            if (dt /= procs(pid)%odt(j)) call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                                    '" must be '//dt_name(procs(pid)%odt(j))//', not '//dt_name(dt))
            if (procs(pid)%ointent(j) == INTENT_IN) then
                call struct_ref(k, sr)
            else if (procs(pid)%ointent(j) == 0 .and. .not. struct_variable(k)) then
                call struct_ref(k, sr)
            else
                call struct_ref_var(k, sr)
            end if
            if (struct_rank(sr) /= procs(pid)%orank(j)) &
                call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name//'" must have rank '// &
                           int_str(int(procs(pid)%orank(j), i8)))
            do m = 1, dtypes(dt)%nleaf
                actual(procs(pid)%ofirst(j) + m - 1) = leaf_node(sr, m)
            end do
        end do
    end subroutine expand_actuals

    recursive subroutine compile_function(pid)
        integer, intent(in) :: pid
        integer :: f, i, j, k, s, sc, id, pc, ty, jf, nat
        logical :: in_spec
        f = procs(pid)%node
        ! A procedure of a native module: its body is a call of the library.
        nat = native_cur
        native_cur = 0
        cur_proc = pid
        call begin_labels()
        procs(pid)%entry = prog%nc + 1
        do i = 1, procs(pid)%npending
            call patch_target(procs(pid)%pending(i), procs(pid)%entry)
        end do
        procs(pid)%npending = 0
        sc = push_scope(procs(pid)%scope)
        cur_scope = sc
        unit_scope = sc
        procs(pid)%body_scope = sc
        nfinloc = 0
        call locate(f)
        if (procs(pid)%recursive) call open_frame(pid)
        do i = 1, procs(pid)%nd
            ty = procs(pid)%dty(i)
            if (procs(pid)%drank(i) == 0) then
                id = add_symbol(procs(pid)%dname(i)%s, ty, procs(pid)%dstore(i), .false.)
            else
                id = add_symbol(procs(pid)%dname(i)%s, ty, 0, .false.)
                syms(id)%rank = procs(pid)%drank(i)
                syms(id)%arr = procs(pid)%dstore(i)
            end if
            syms(id)%intent_in = procs(pid)%dintent(i) == INTENT_IN
            syms(id)%pres = procs(pid)%dpres(i)
            syms(id)%is_alloc = procs(pid)%dalloc(i)
            syms(id)%cdeferred = procs(pid)%ddefer(i)
            syms(id)%is_pointer = procs(pid)%dpointer(i)
            syms(id)%ptr_scalar = procs(pid)%dptr_scalar(i)
            syms(id)%ptr_dt = procs(pid)%dptr_dt(i)
            syms(id)%is_any = procs(pid)%dany(i)
            if (procs(pid)%dproc(i) > 0) then
                ! A dummy procedure: calls go through its value.
                k = add_symbol(procs(pid)%dname(i)%s//'$pv', TY_I8, procs(pid)%dstore(i), .false.)
                syms(k)%intent_in = procs(pid)%dintent(i) == INTENT_IN .or. .not. procs(pid)%dprocptr(i)
                syms(k)%pres = procs(pid)%dpres(i)
                syms(id)%ty = procs(procs(pid)%dproc(i))%rty
                if (procs(procs(pid)%dproc(i))%implicit_iface) syms(id)%ty = procs(pid)%dprocty(i)
                syms(id)%proc = procs(pid)%dproc(i)
                syms(id)%pslot = procs(pid)%dstore(i)
                syms(id)%rank = procs(procs(pid)%dproc(i))%rrank
                syms(id)%slot = 0
                syms(id)%is_pointer = procs(pid)%dprocptr(i)
            end if
            if (procs(pid)%dptr_dt(i) > 0 .and. procs(pid)%drank(i) > 0) then
                ! A CLASS array: its handles, and their alias.
                syms(id)%is_class = procs(pid)%dcls(i)
                k = add_symbol(procs(pid)%dname(i)%s//'$h', TY_I8, 0, .false.)
                syms(k)%rank = procs(pid)%drank(i)
                syms(k)%arr = procs(pid)%dstore(i)
                syms(k)%is_alloc = procs(pid)%dalloc(i)
                syms(k)%intent_in = procs(pid)%dintent(i) == INTENT_IN
            else if (procs(pid)%dptr_dt(i) > 0 .and. index(procs(pid)%dname(i)%s, '%') == 0) then
                ! The pointer (a structure) and its handle, which is the dummy.
                syms(id)%ty = TY_DT
                syms(id)%dt = procs(pid)%dptr_dt(i)
                syms(id)%is_pointer = .not. procs(pid)%dcls(i)
                syms(id)%is_class = procs(pid)%dcls(i)
                k = add_symbol(procs(pid)%dname(i)%s//'$h', TY_I8, procs(pid)%dstore(i), .false.)
                syms(k)%ptr_dt = procs(pid)%dptr_dt(i)
                syms(k)%intent_in = procs(pid)%dintent(i) == INTENT_IN
            end if
            ! An INTENT(OUT) argument is undefined (or unallocated) on entry
            ! (after finalization, for a structure: below).
            if (procs(pid)%dintent(i) == INTENT_OUT .and. procs(pid)%dshape(i) == 0 .and. &
                .not. final_out(pid, i)) then
                if (procs(pid)%dpointer(i)) then
                    pc = emit(OP_PNULLIFY, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                else if (procs(pid)%dalloc(i)) then
                    pc = emit(OP_AFREE, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                else if (procs(pid)%drank(i) == 0) then
                    pc = emit(OP_UNDEF, 0, procs(pid)%dstore(i), bank_of(ty), 0, 0, at_line, at_col)
                else if (procs(pid)%dopt(i)) then
                    ! Only a present OPTIONAL array can be made undefined.
                    jf = emit(OP_JMPF, 0, procs(pid)%dpres(i), 0, 0, 0, at_line, at_col)
                    pc = emit(OP_AUNDEF, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                    call patch_target(jf, prog%nc + 1)
                else
                    pc = emit(OP_AUNDEF, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                end if
            end if
        end do
        ! Explicit-shape and assumed-size dummies take their declared bounds,
        ! which may use the other arguments.
        do i = 1, procs(pid)%nd
            if (procs(pid)%dshape(i) /= 0) call emit_rebound(procs(pid)%dstore(i), procs(pid)%dshape(i))
        end do
        ! Derived-type dummies: a symbol for the structure, whose leaves are above.
        do i = 1, procs(pid)%ono
            if (procs(pid)%odt(i) == 0) cycle
            id = add_symbol(procs(pid)%oname(i)%s, TY_DT, 0, .false.)
            syms(id)%dt = procs(pid)%odt(i)
            syms(id)%rank = procs(pid)%orank(i)
            syms(id)%intent_in = procs(pid)%ointent(i) == INTENT_IN
        end do
        ! INTENT(OUT) structures of types with finalization: finalized, then
        ! undefined.
        do i = 1, procs(pid)%nd
            if (procs(pid)%dintent(i) /= INTENT_OUT .or. procs(pid)%dshape(i) /= 0) cycle
            if (procs(pid)%dptr_dt(i) > 0 .and. procs(pid)%drank(i) == 0 .and. procs(pid)%dcls(i)) then
                if (needs_final(procs(pid)%dptr_dt(i), .true.)) &
                    call finalize_handle(name_node_of(lookup(procs(pid)%dname(i)%s//'$h')), procs(pid)%dptr_dt(i), .true.)
            end if
        end do
        do j = 1, procs(pid)%ono
            if (procs(pid)%odt(j) == 0 .or. procs(pid)%ointent(j) /= INTENT_OUT) cycle
            if (.not. fin_static(procs(pid)%odt(j))) cycle
            call finalize_entity(procs(pid)%oname(j)%s)
            do i = procs(pid)%ofirst(j), procs(pid)%ofirst(j) + dtypes(procs(pid)%odt(j))%nleaf - 1
                if (procs(pid)%dshape(i) /= 0) cycle
                if (procs(pid)%dpointer(i)) then
                    pc = emit(OP_PNULLIFY, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                else if (procs(pid)%dalloc(i)) then
                    pc = emit(OP_AFREE, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                else if (procs(pid)%drank(i) == 0) then
                    pc = emit(OP_UNDEF, 0, procs(pid)%dstore(i), bank_of(procs(pid)%dty(i)), 0, 0, at_line, at_col)
                else
                    pc = emit(OP_AUNDEF, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                end if
            end do
        end do
        ! INTENT(OUT) structures take their default values.
        do j = 1, procs(pid)%ono
            if (procs(pid)%odt(j) == 0 .or. procs(pid)%ointent(j) /= INTENT_OUT) cycle
            do i = procs(pid)%ofirst(j), procs(pid)%ofirst(j) + dtypes(procs(pid)%odt(j))%nleaf - 1
                k = i - procs(pid)%ofirst(j) + 1
                if (dtypes(procs(pid)%odt(j))%leaves(k)%init_slot == 0) cycle
                if (procs(pid)%drank(i) == 0 .and. procs(pid)%dshape(i) == 0 .and. .not. procs(pid)%dpointer(i) &
                    .and. .not. procs(pid)%dalloc(i)) then
                    pc = emit(mov_op(procs(pid)%dty(i)), procs(pid)%dstore(i), &
                              dtypes(procs(pid)%odt(j))%leaves(k)%init_slot, 0, 0, 0, at_line, at_col)
                else if (procs(pid)%drank(i) > 0 .and. .not. procs(pid)%dpointer(i) .and. .not. procs(pid)%dalloc(i)) then
                    pc = emit(OP_AFILL, 0, procs(pid)%dstore(i), dtypes(procs(pid)%odt(j))%leaves(k)%init_slot, &
                              0, 0, at_line, at_col)
                end if
            end do
        end do
        ty = procs(pid)%rty
        if (procs(pid)%is_sub) then
            continue
        else if (ty == TY_DT) then
            call declare_result_leaves(pid)
        else if (procs(pid)%rrank == 0) then
            id = add_symbol(procs(pid)%rname, ty, procs(pid)%rstore, .false.)
            syms(id)%cdeferred = procs(pid)%rcdeferred
            pc = emit(OP_UNDEF, 0, procs(pid)%rstore, bank_of(ty), 0, 0, at_line, at_col)
        else
            id = add_symbol(procs(pid)%rname, ty, 0, .false.)
            syms(id)%rank = procs(pid)%rrank
            syms(id)%arr = procs(pid)%rstore
            syms(id)%is_alloc = procs(pid)%ralloc
            pc = emit(OP_AFREE, 0, procs(pid)%rstore, 0, 0, 0, at_line, at_col)
        end if
        in_spec = .true.
        do k = 1, nkids(f)
            s = kid(f, k)
            call locate(s)
            select case (nodes(s)%kind)
            case (N_USE)
                if (.not. in_spec) call error('USE statements must come first')
                call import_use(s)
            case (N_IMPLICIT_NONE)
                if (.not. in_spec) call error('IMPLICIT NONE must come before executable statements')
                scopes(sc)%implicit_none = .true.
                scopes(sc)%none_stated = .true.
            case (N_DECL)
                if (.not. in_spec) call error('declarations must come before executable statements')
                call declare(s)
            case (N_TYPEDEF)
                if (.not. in_spec) call error('type definitions must come before executable statements')
                call compile_typedef(s)
            case (N_DATA)
                call gen_data(s)
            case (N_INTERFACE)
                call declare_interface(s)
            case (N_CONTAINS)
                exit
            case default
                if (nat > 0) exit
                if (in_spec) then
                    call declare_internals(f, sc)
                    call allocate_result(pid)
                end if
                in_spec = .false.
                call gen_stmt(s)
            end select
        end do
        if (nat > 0) then
            call locate(f)
            call allocate_result(pid)
            call gen_native(pid, nat)
        else if (in_spec) then
            call declare_internals(f, sc)
            call allocate_result(pid)
        end if
        call locate(f)
        call emit_return()
        if (procs(pid)%recursive) call close_frame(pid)
        call resolve_labels()
        if (nat == 0) call compile_internals(f)
        cur_proc = 0
        cur_scope = procs(pid)%scope
        unit_scope = cur_scope
    end subroutine compile_function

    recursive subroutine emit_rebound(arr, shape)
        integer, intent(in) :: arr, shape
        integer :: dm, spec, pc, star
        type(val_t) :: lo, hi
        star = 0
        do dm = 1, nkids(shape)
            spec = kid(shape, dm)
            call locate(spec)
            if (nodes(spec)%kind == N_RANGE) then
                lo = constant_int(1_i8, TY_I8)
                if (nodes(spec)%a /= 0) lo = bound_expr(nodes(spec)%a)
                if (nodes(spec)%ival == 1) then
                    star = 1
                    hi = lo
                else
                    hi = bound_expr(nodes(spec)%b)
                end if
            else
                lo = constant_int(1_i8, TY_I8)
                hi = bound_expr(spec)
            end if
            pc = emit(OP_ADIM, 0, dm, lo%slot, hi%slot, 0, at_line, at_col)
        end do
        pc = emit(OP_REBOUND, arr, 0, 0, 0, star, at_line, at_col)
    contains
        recursive function bound_expr(e) result(v)
            integer, intent(in) :: e
            type(val_t) :: v
            v = gen_expr(e)
            if (.not. is_int(v%ty)) call error_at(e, 'array bounds must be INTEGER, not '//type_name(v%ty))
        end function bound_expr
    end subroutine emit_rebound

    ! Symbols for a derived-type result and its leaves, which become undefined
    ! (or take their default values) on entry.
    subroutine declare_result_leaves(pid)
        integer, intent(in) :: pid
        integer :: dt, m, id, st, pc
        type(leaf_t) :: lf
        character(:), allocatable :: full
        dt = procs(pid)%rdt
        id = add_symbol(procs(pid)%rname, TY_DT, 0, .false.)
        syms(id)%dt = dt
        do m = 1, dtypes(dt)%nleaf
            lf = dtypes(dt)%leaves(m)
            full = procs(pid)%rname//'%'//lf%path
            st = procs(pid)%rl_store(m)
            if (lf%rank == 0) then
                id = add_symbol(full, lf%ty, st, .false.)
                syms(id)%cdeferred = lf%deferred
                syms(id)%ptr_dt = lf%ptr_dt
                syms(id)%is_class = lf%is_class
                syms(id)%is_any = lf%is_any
                syms(id)%ppc_iface = lf%pproc
                if (lf%init_slot /= 0) then
                    pc = emit(mov_op(lf%ty), st, lf%init_slot, 0, 0, 0, at_line, at_col)
                else
                    pc = emit(OP_UNDEF, 0, st, bank_of(lf%ty), 0, 0, at_line, at_col)
                end if
            else if (lf%alloc) then
                id = add_symbol(full, lf%ty, 0, .false.)
                syms(id)%rank = lf%rank
                syms(id)%arr = st
                syms(id)%is_alloc = .true.
                pc = emit(OP_AFREE, 0, st, 0, 0, 0, at_line, at_col)
            else if (lf%pointer) then
                id = add_symbol(full, lf%ty, 0, .false.)
                syms(id)%rank = lf%rank
                syms(id)%arr = st
                syms(id)%is_pointer = .true.
                syms(id)%ptr_scalar = lf%ptr_scalar
                pc = emit(OP_PNULLIFY, 0, st, 0, 0, 0, at_line, at_col)
            else
                id = add_symbol(full, lf%ty, 0, .false.)
                syms(id)%rank = lf%rank
                syms(id)%arr = st
                call allocate_constant(st, lf%lo, lf%ext, lf%rank)
                if (lf%init_slot /= 0) pc = emit(OP_AFILL, 0, st, lf%init_slot, 0, 0, at_line, at_col)
            end if
        end do
    end subroutine declare_result_leaves

    ! An explicit-shape array result is allocated on entry, after the
    ! declarations, since its bounds may use the arguments.
    subroutine allocate_result(pid)
        integer, intent(in) :: pid
        integer :: pc
        type(val_t) :: lv
        if (procs(pid)%rlen_node /= 0) then
            if (procs(pid)%rrank == 0) then
                call init_length(procs(pid)%rstore, procs(pid)%rlen_node)
            else
                lv = gen_expr(procs(pid)%rlen_node)
                if (.not. is_int(lv%ty)) call error_at(procs(pid)%rlen_node, 'a CHARACTER length must be INTEGER')
                pc = emit(OP_ACLEN, procs(pid)%rstore, lv%slot, 0, 0, 0, at_line, at_col)
            end if
        end if
        if (procs(pid)%rshape == 0) return
        call allocate_automatic(procs(pid)%rstore, procs(pid)%rshape, procs(pid)%rname)
    end subroutine allocate_result

    ! Allocate the local array arr on entry, with bounds evaluated then.
    subroutine allocate_automatic(arr, shape, name)
        integer, intent(in) :: arr, shape
        character(*), intent(in) :: name
        integer :: dm, spec, pc
        type(val_t) :: lo, hi
        call locate(shape)
        pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
        do dm = 1, nkids(shape)
            spec = kid(shape, dm)
            if (nodes(spec)%kind == N_RANGE) then
                if (nodes(spec)%b == 0 .or. nodes(spec)%ival /= 0) &
                    call error_at(spec, 'array "'//name//'" needs explicit bounds or the ALLOCATABLE attribute')
                lo = bound_expr(nodes(spec)%a)
                hi = bound_expr(nodes(spec)%b)
            else
                lo = constant_int(1_i8, TY_I8)
                hi = bound_expr(spec)
            end if
            call locate(shape)
            pc = emit(OP_ADIM, 0, dm, lo%slot, hi%slot, 0, at_line, at_col)
        end do
        pc = emit(OP_ALLOC, 0, arr, 0, 0, 0, at_line, at_col)
    contains
        function bound_expr(e) result(v)
            integer, intent(in) :: e
            type(val_t) :: v
            v = gen_expr(e)
            if (.not. is_int(v%ty)) call error_at(e, 'array bounds must be INTEGER, not '//type_name(v%ty))
        end function bound_expr
    end subroutine allocate_automatic

    recursive subroutine emit_return()
        integer :: pc, msg
        character(:), allocatable :: what
        if (nfinloc > 0) call finalize_locals(0)
        if (procs(cur_proc)%is_sub .or. procs(cur_proc)%rty == TY_DT) then
            if (procs(cur_proc)%recursive) call frame_epilogue(cur_proc)
            pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
            return
        end if
        if (procs(cur_proc)%rrank == 0) then
            what = 'setting'
        else
            what = 'allocating'
        end if
        msg = new_string('function "'//procs(cur_proc)%name//'" returns without '//what//' its result "'// &
                         procs(cur_proc)%rname//'"')
        if (procs(cur_proc)%rrank == 0) then
            pc = emit(OP_RESULT_DEF, 0, procs(cur_proc)%rstore, bank_of(procs(cur_proc)%rty), msg, 0, at_line, at_col)
        else
            pc = emit(OP_RESULT_DEF, 0, procs(cur_proc)%rstore, 0, msg, 0, at_line, at_col)
        end if
        if (procs(cur_proc)%recursive) call frame_epilogue(cur_proc)
        pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
    end subroutine emit_return

    ! A recursive procedure: its frame is all the slots and arrays created
    ! from here to the end of its compilation, starting with storage for its
    ! arguments and result separate from what callers use. On entry the frame
    ! of an active call is saved and the arguments are moved in.
    subroutine open_frame(pid)
        integer, intent(in) :: pid
        integer :: fid, i, st, pc, a, m
        fid = new_frame()
        procs(pid)%frame = fid
        prog%frames(fid)%ilo = prog%ni + 1
        prog%frames(fid)%rlo = prog%nr + 1
        prog%frames(fid)%llo = prog%nl + 1
        prog%frames(fid)%clo = prog%ncs + 1
        prog%frames(fid)%zlo = prog%nz + 1
        prog%frames(fid)%alo = prog%narr + 1
        do i = 1, procs(pid)%nd
            st = procs(pid)%xstore(i)
            if (procs(pid)%drank(i) == 0) then
                procs(pid)%dstore(i) = new_slot(bank_of(procs(pid)%dty(i)), procs(pid)%dname(i)%s, .false.)
            else
                a = new_array(procs(pid)%dname(i)%s, procs(pid)%drank(i))
                prog%arrays(a)%bank = prog%arrays(st)%bank
                prog%arrays(a)%kind = prog%arrays(st)%kind
                prog%arrays(a)%clen = prog%arrays(st)%clen
                prog%arrays(a)%lo = prog%arrays(st)%lo
                procs(pid)%dstore(i) = a
            end if
            if (procs(pid)%dopt(i)) then
                procs(pid)%dpres(i) = new_slot(BANK_LOGICAL, '', .false.)
                if (procs(pid)%drank(i) == 0) then
                    call add_optional(bank_of(procs(pid)%dty(i)), procs(pid)%dstore(i), procs(pid)%dpres(i))
                else
                    call add_optional(0, procs(pid)%dstore(i), procs(pid)%dpres(i))
                end if
            end if
        end do
        if (.not. procs(pid)%is_sub) then
            if (procs(pid)%rty == TY_DT) then
                do m = 1, dtypes(procs(pid)%rdt)%nleaf
                    procs(pid)%rl_store(m) = leaf_storage(procs(pid)%rname//'%'// &
                                                          dtypes(procs(pid)%rdt)%leaves(m)%path, &
                                                          dtypes(procs(pid)%rdt)%leaves(m))
                end do
            else if (procs(pid)%rrank == 0) then
                st = procs(pid)%xrstore
                procs(pid)%rstore = new_slot(bank_of(procs(pid)%rty), procs(pid)%rname, .false.)
                if (procs(pid)%rty == TY_STR) prog%cinit(procs(pid)%rstore)%s = prog%cinit(st)%s
            else
                st = procs(pid)%xrstore
                a = new_array(procs(pid)%rname, procs(pid)%rrank)
                prog%arrays(a)%bank = prog%arrays(st)%bank
                prog%arrays(a)%kind = prog%arrays(st)%kind
                prog%arrays(a)%clen = prog%arrays(st)%clen
                prog%arrays(a)%is_allocatable = prog%arrays(st)%is_allocatable
                procs(pid)%rstore = a
            end if
        end if
        pc = emit(OP_FRAME_SAVE, 0, fid, 0, 0, 0, at_line, at_col)
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0) then
                pc = emit(OP_MOVX, procs(pid)%dstore(i), procs(pid)%xstore(i), bank_of(procs(pid)%dty(i)), 0, 0, &
                          at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(pid)%dstore(i), procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            end if
            if (procs(pid)%dopt(i)) pc = emit(OP_MOVX, procs(pid)%dpres(i), procs(pid)%xpres(i), BANK_LOGICAL, 0, 0, &
                                              at_line, at_col)
        end do
    end subroutine open_frame

    ! Before returning from a recursive procedure: move the result and the
    ! arguments back to the callers' storage, then restore the saved frame.
    subroutine frame_epilogue(pid)
        integer, intent(in) :: pid
        integer :: i, m, pc
        if (.not. procs(pid)%is_sub) then
            if (procs(pid)%rty == TY_DT) then
                do m = 1, dtypes(procs(pid)%rdt)%nleaf
                    if (dtypes(procs(pid)%rdt)%leaves(m)%rank == 0) then
                        pc = emit(OP_MOVX, procs(pid)%xrl(m), procs(pid)%rl_store(m), &
                                  bank_of(dtypes(procs(pid)%rdt)%leaves(m)%ty), 0, 0, at_line, at_col)
                    else
                        pc = emit(OP_AMOVE, procs(pid)%xrl(m), procs(pid)%rl_store(m), 0, 0, 0, at_line, at_col)
                    end if
                end do
            else if (procs(pid)%rrank == 0) then
                pc = emit(OP_MOVX, procs(pid)%xrstore, procs(pid)%rstore, bank_of(procs(pid)%rty), 0, 0, at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(pid)%xrstore, procs(pid)%rstore, 0, 0, 0, at_line, at_col)
            end if
        end if
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0) then
                if (procs(pid)%dintent(i) /= INTENT_IN) &
                    pc = emit(OP_MOVX, procs(pid)%xstore(i), procs(pid)%dstore(i), bank_of(procs(pid)%dty(i)), 0, 0, &
                              at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(pid)%xstore(i), procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
            end if
        end do
        pc = emit(OP_FRAME_RESTORE, 0, procs(pid)%frame, 0, 0, 0, at_line, at_col)
    end subroutine frame_epilogue

    subroutine close_frame(pid)
        integer, intent(in) :: pid
        integer :: fid
        fid = procs(pid)%frame
        prog%frames(fid)%ihi = prog%ni
        prog%frames(fid)%rhi = prog%nr
        prog%frames(fid)%lhi = prog%nl
        prog%frames(fid)%chi = prog%ncs
        prog%frames(fid)%zhi = prog%nz
        prog%frames(fid)%ahi = prog%narr
    end subroutine close_frame

    ! Rank of a reference to function pid: an elemental function has the rank
    ! of its array arguments.
    recursive integer function user_call_rank(n, pid) result(r)
        integer, intent(in) :: n, pid
        integer :: i, k
        if (.not. procs(pid)%elemental) then
            r = procs(pid)%rrank
            return
        end if
        r = 0
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
            r = conform_rank(r, rank_of(k), n)
        end do
    end function user_call_rank

    ! Call of function pid at node n.
    recursive function gen_user_call(n, pid) result(v)
        integer, intent(in) :: n, pid
        type(val_t) :: v
        integer :: nd, i, k, pc, t, mark
        integer, allocatable :: actual(:), how(:), idx_of(:)
        type(val_t), allocatable :: vals(:)
        character(len=63), allocatable :: dn(:)
        character(:), allocatable :: fname, dname
        call locate(n)
        fname = procs(pid)%name
        if (procs(pid)%is_sub) call error('"'//fname//'" is a subroutine; call it with CALL')
        if (const_mode) call error('function "'//fname//'" cannot be used in a constant expression')
        call check_external_type(n, pid)
        call check_external_interface(n, pid)
        if (in_pure() .and. .not. procs(pid)%pure) &
            call error('"'//fname//'" is not pure, so '//unit_name()//' cannot call it')
        nd = procs(pid)%nd
        allocate (actual(nd), vals(nd), dn(nd), how(nd), idx_of(nd))
        idx_of = 0
        mark = ncopyback
        call expand_actuals(n, pid, actual)
        how = 0
        do i = 1, nd
            k = actual(i)
            dname = procs(pid)%dname(i)%s
            if (k == 0) then
                if (.not. procs(pid)%dopt(i)) &
                    call error_at(n, 'function "'//fname//'" requires the argument "'//dname//'"')
                how(i) = -1
                cycle
            end if
            if (passes_optional(k, pid, i)) then
                how(i) = -2
                vals(i) = val_t(passed_store(k), procs(pid)%dty(i))
                if (syms(lookup(nodes(k)%name))%ty /= procs(pid)%dty(i)) &
                    call error_at(k, 'argument "'//dname//'" of "'//fname//'" must be '// &
                                  type_name(procs(pid)%dty(i))//', not '//type_name(syms(lookup(nodes(k)%name))%ty))
                cycle
            end if
            if (procs(pid)%dalloc(i) .or. procs(pid)%dpointer(i)) then
                how(i) = -3
                vals(i) = val_t(alloc_actual(k, pid, i, 'function "'//fname//'"'), procs(pid)%dty(i))
                cycle
            end if
            if (procs(pid)%drank(i) == 0) then
                if (.not. procs(pid)%elemental .and. rank_of(k) > 0) &
                    call error_at(k, 'argument "'//dname//'" of "'//fname//'" must be a scalar')
                vals(i) = gen_expr(k)
            else if (procs(pid)%dshape(i) /= 0) then
                ! Sequence association: any array, or an array element to start from.
                if (rank_of(k) == 0) then
                    how(i) = -4
                    vals(i) = val_t(element_start(k, idx_of(i)), 0)
                    vals(i)%ty = syms(lookup(nodes(k)%name))%ty
                else
                    vals(i) = gen_array(k, TY_NONE)
                end if
            else
                if (rank_of(k) /= procs(pid)%drank(i)) &
                    call error_at(k, 'argument "'//dname//'" of "'//fname//'" must be an array of rank '// &
                                  int_str(int(procs(pid)%drank(i), i8)))
                vals(i) = gen_array(k, TY_NONE)
            end if
            if (vals(i)%ty /= procs(pid)%dty(i)) &
                call error_at(k, 'argument "'//dname//'" of "'//fname//'" must be '//type_name(procs(pid)%dty(i))// &
                              ', not '//type_name(vals(i)%ty))
        end do
        call locate(n)
        do i = 1, nd
            if (how(i) == -1) then
                call pass_absent(pid, i)
            else if (how(i) == -2) then
                call pass_optional(pid, i, actual(i))
            else if (how(i) == -3) then
                call pass_present(pid, i)
                pc = emit(OP_AMOVE, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
            else if (how(i) == -4) then
                call pass_present(pid, i)
                pc = emit(OP_BIND_AT, procs(pid)%xstore(i), vals(i)%slot, idx_of(i), 0, 0, at_line, at_col)
            else
                call pass_present(pid, i)
                if (procs(pid)%drank(i) == 0) then
                    pc = emit(mov_op(vals(i)%ty), procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                else
                    pc = emit(OP_BIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                end if
            end if
        end do
        call emit_call(n, pid, actual)
        call add_edge(cur_proc, pid)
        do i = 1, nd
            if (how(i) == -3) pc = emit(OP_AMOVE, vals(i)%slot, procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            if (how(i) == -4) pc = emit(OP_UNBIND_AT, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
        end do
        call finish_copies(mark)
        if (procs(pid)%rty == TY_DT) then
            last_hidden = hidden_struct(procs(pid)%rdt)
            if (nfinals_total > 0) then
                if (fin_static(procs(pid)%rdt)) call pend_result(last_hidden, procs(pid)%rdt)
            end if
            do i = 1, dtypes(procs(pid)%rdt)%nleaf
                t = lookup(last_hidden//'%'//dtypes(procs(pid)%rdt)%leaves(i)%path)
                if (dtypes(procs(pid)%rdt)%leaves(i)%deferred) then
                    pc = emit(OP_MOVX, syms(t)%slot, procs(pid)%xrl(i), BANK_CHAR, 0, 0, at_line, at_col)
                else if (syms(t)%rank == 0) then
                    pc = emit(mov_op(syms(t)%ty), syms(t)%slot, procs(pid)%xrl(i), 0, 0, 0, at_line, at_col)
                else if (dtypes(procs(pid)%rdt)%leaves(i)%alloc .or. dtypes(procs(pid)%rdt)%leaves(i)%pointer) then
                    pc = emit(OP_AMOVE, syms(t)%arr, procs(pid)%xrl(i), 0, 0, 0, at_line, at_col)
                else
                    pc = emit(OP_TAKE, syms(t)%arr, procs(pid)%xrl(i), 0, 0, 0, at_line, at_col)
                end if
            end do
            v = val_t(0, TY_DT)
        else if (procs(pid)%rrank == 0) then
            v = temp(procs(pid)%rty)
            pc = emit(mov_op(v%ty), v%slot, procs(pid)%xrstore, 0, 0, 0, at_line, at_col)
        else
            t = new_temp_array(procs(pid)%rrank, procs(pid)%rty)
            pc = emit(OP_TAKE, t, procs(pid)%xrstore, 0, 0, 0, at_line, at_col)
            v = val_t(t, procs(pid)%rty)
        end if
    end function gen_user_call

    ! An array element k = a(i, j) passed to an explicit-shape or assumed-size
    ! dummy: the array, with the element's 0-based index in slot idx.
    recursive integer function element_start(k, idx) result(arr)
        integer, intent(in) :: k
        integer, intent(out) :: idx
        integer :: id
        call locate(k)
        id = 0
        if (nodes(k)%kind == N_CALL) id = lookup(nodes(k)%name)
        if (id == 0) call error('an array dummy argument needs an array or an array element')
        if (syms(id)%rank == 0 .or. syms(id)%proc > 0) &
            call error('an array dummy argument needs an array or an array element')
        idx = gen_index(k, id)
        arr = syms(id)%arr
    end function element_start

    ! Whether actual argument k is a variable that a call may define.
    logical function definable_actual(k) result(yes)
        integer, intent(in) :: k
        integer :: id
        yes = .false.
        if (nodes(k)%kind /= N_NAME .and. nodes(k)%kind /= N_CALL) return
        id = lookup(nodes(k)%name)
        if (id == 0) then
            yes = nodes(k)%kind == N_NAME .and. .not. scopes(cur_scope)%implicit_none
            return
        end if
        if (syms(id)%proc > 0 .or. syms(id)%is_param .or. syms(id)%intent_in .or. syms(id)%active_do) return
        if (syms(id)%is_type .or. syms(id)%ty == TY_NONE) return
        if (nodes(k)%kind == N_CALL .and. syms(id)%rank == 0) return
        if (syms(id)%is_global .and. in_pure()) return
        yes = .true.
    end function definable_actual

    ! The array passed to ALLOCATABLE dummy i of pid: an ALLOCATABLE array
    ! variable (or component) of the same type and rank. Its descriptor is
    ! moved to the dummy for the call and back afterwards.
    integer function alloc_actual(k, pid, i, what) result(arr)
        integer, intent(in) :: k, pid, i
        character(*), intent(in) :: what
        integer :: id
        call locate(k)
        id = 0
        if (procs(pid)%dpointer(i)) then
            id = pointer_of(k)
            if (id == 0) call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' is a POINTER, so it '// &
                                    'must be a pointer')
            if (syms(id)%ptr_scalar .neqv. procs(pid)%dptr_scalar(i)) &
                call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' must be a pointer of rank '// &
                           int_str(int(merge(0, procs(pid)%drank(i), procs(pid)%dptr_scalar(i)), i8)))
        end if
        if (nodes(k)%kind == N_NAME .and. id == 0) id = lookup(nodes(k)%name)
        if (id == 0) call alloc_error()
        if (.not. (syms(id)%is_alloc .or. syms(id)%is_pointer) .or. syms(id)%rank == 0 .or. syms(id)%proc > 0) &
            call alloc_error()
        if (syms(id)%is_pointer .neqv. procs(pid)%dpointer(i)) call alloc_error()
        if (syms(id)%ty /= procs(pid)%dty(i)) &
            call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' must be '// &
                       type_name(procs(pid)%dty(i))//', not '//type_name(syms(id)%ty))
        if (syms(id)%rank /= procs(pid)%drank(i)) &
            call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' must be an array of rank '// &
                       int_str(int(procs(pid)%drank(i), i8)))
        if (procs(pid)%dintent(i) /= INTENT_IN) call check_not_intent_in(id)
        arr = syms(id)%arr
    contains
        subroutine alloc_error()
            call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' is ALLOCATABLE, so it must be an '// &
                       'ALLOCATABLE array variable')
        end subroutine alloc_error
    end function alloc_actual

    ! The CALL of pid for call node n (actual: the expanded actual arguments):
    ! through a dispatch table for a type-bound call on a polymorphic object.
    recursive subroutine emit_call(n, pid, actual)
        integer, intent(in) :: n, pid
        integer, intent(in) :: actual(:)
        integer :: pc, d, t, h
        type(val_t) :: tid
        if (nodes(n)%branches > 0) then
            d = nodes(n)%branches
            h = actual(procs(pid)%ofirst(dispatches(d)%pass))
            t = new_node(N_CALL, at_line, at_col)
            nodes(t)%name = tid_name(dispatches(d)%dt)
            call add_kid(t, h)
            tid = gen_expr(t)
            call locate(n)
            pc = emit(OP_DISPATCH, 0, dispatches(d)%table, tid%slot, 0, 0, at_line, at_col)
            return
        end if
        if (nodes(n)%branches == -5) then
            ! Through a procedure pointer component (its value is node c).
            tid = gen_expr(nodes(n)%c)
            call locate(n)
            d = new_string('a procedure pointer component is called but is not associated with a procedure')
            pc = emit(OP_CALLP, 0, tid%slot, ptab_of(pid), d, 0, at_line, at_col)
            return
        end if
        if (nodes(n)%kind == N_CALL .or. (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a == 0)) then
            h = lookup(nodes(n)%name)
            if (h > 0) then
                if (syms(h)%pslot > 0) then
                    ! Through a procedure dummy or pointer.
                    d = new_string('procedure "'//nodes(n)%name//'" is called but is not associated with a procedure')
                    pc = emit(OP_CALLP, 0, syms(h)%pslot, ptab_of(pid), d, 0, at_line, at_col)
                    return
                end if
            end if
        end if
        if (procs(pid)%abstract_iface) call error('"'//procs(pid)%name//'" is an abstract interface, not a procedure')
        pc = emit(OP_CALL, 0, procs(pid)%entry, 0, 0, 0, at_line, at_col)
        if (procs(pid)%entry == 0) then
            if (procs(pid)%npending == size(procs(pid)%pending)) call grow_pending(pid)
            procs(pid)%npending = procs(pid)%npending + 1
            procs(pid)%pending(procs(pid)%npending) = pc
        end if
    end subroutine emit_call

    ! The dispatch tables, once every procedure is compiled: for each type
    ! that extends the declared one, its procedure for the binding (through a
    ! stub when that is not the declared type's procedure).
    subroutine build_dispatch()
        integer :: d, t, b, id, pid, base
        type(dtab_t), allocatable :: tmp(:)
        ! The arrays of each hierarchy, for copies of objects; roots and counts.
        allocate (prog%type_root(max(ndtypes, 1)), prog%root_count(max(ndtypes, 1)))
        prog%root_count = 0
        do t = 1, ndtypes
            prog%type_root(t) = dtypes(t)%root
            prog%root_count(t) = dtypes(t)%heap_count
        end do
        allocate (prog%hier(max(ndtypes, 1)))
        do t = 1, ndtypes
            if (dtypes(t)%ncols > 0) then
                prog%hier(t)%v = dtypes(t)%cols(1:dtypes(t)%ncols)
            else
                allocate (prog%hier(t)%v(0))
            end if
        end do
        if (ndispatch == 0) return
        allocate (prog%type_names(ndtypes))
        do t = 1, ndtypes
            prog%type_names(t)%s = dt_name(t)
        end do
        do d = 1, ndispatch
            base = dispatches(d)%base
            allocate (prog%dtabs(dispatches(d)%table)%pc(ndtypes))
            prog%dtabs(dispatches(d)%table)%pc = 0
            prog%dtabs(dispatches(d)%table)%what = 'binding "'//dispatches(d)%binding//'" of '// &
                                                   dt_name(dispatches(d)%dt)
            do t = 1, ndtypes
                if (.not. extends_type(t, dispatches(d)%dt)) cycle
                if (dtypes(t)%abstract) cycle
                b = find_binding(t, dispatches(d)%binding)
                if (b == 0) cycle
                if (dtypes(t)%binds(b)%deferred) cycle
                id = find_in_scope(dtypes(t)%binds(b)%scope, dtypes(t)%binds(b)%proc)
                if (id == 0) cycle
                pid = syms(id)%proc
                if (pid == 0) cycle
                if (pid == base) then
                    prog%dtabs(dispatches(d)%table)%pc(t) = procs(base)%entry
                else
                    prog%dtabs(dispatches(d)%table)%pc(t) = stub(base, pid)
                end if
            end do
        end do
        if (allocated(tmp)) continue
    end subroutine build_dispatch

    ! The tables for calls through procedure dummies and pointers: for each
    ! interface, the entry of each procedure that may be called through it
    ! (its own, or a stub that moves the arguments).
    subroutine build_ptabs()
        integer :: t, k, tp
        if (nptab == 0) return
        allocate (prog%ptabs(nptab))
        do t = 1, nptab
            allocate (prog%ptabs(t)%pc(max(nprocs, 1)))
            prog%ptabs(t)%pc = 0
            if (procs(ptab_iface(t))%made_iface) then
                prog%ptabs(t)%what = 'the procedure passed as "'//procs(ptab_iface(t))%rname// &
                                     '" does not match the arguments of this call'
            else
                prog%ptabs(t)%what = 'the procedure called through interface "'//procs(ptab_iface(t))%name// &
                                     '" does not have its interface'
            end if
            do k = 1, nptarget
                tp = ptargets(k)
                if (.not. same_interface(ptab_iface(t), tp)) cycle
                if (tp == ptab_iface(t)) then
                    prog%ptabs(t)%pc(tp) = procs(tp)%entry
                else
                    prog%ptabs(t)%pc(tp) = stub(ptab_iface(t), tp)
                end if
            end do
        end do
    end subroutine build_ptabs

    ! Code that calls override pid with the arguments set for base (the
    ! same interface): the arguments are moved in, and the results out.
    integer function stub(base, pid) result(entry)
        integer, intent(in) :: base, pid
        integer :: i, pc, m
        integer, allocatable :: tmp(:, :)
        do i = 1, nstubs
            if (stubs(1, i) == base .and. stubs(2, i) == pid) then
                entry = stubs(3, i)
                return
            end if
        end do
        call locate(procs(pid)%node)
        if (procs(base)%nd /= procs(pid)%nd .or. (procs(base)%is_sub .neqv. procs(pid)%is_sub)) &
            call error('"'//procs(pid)%name//'" overrides "'//procs(base)%name//'" but has a different interface')
        entry = prog%nc + 1
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0) then
                pc = emit(OP_MOVX, procs(pid)%xstore(i), procs(base)%xstore(i), bank_of(procs(pid)%dty(i)), 0, 0, &
                          at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(pid)%xstore(i), procs(base)%xstore(i), 0, 0, 0, at_line, at_col)
            end if
            if (procs(pid)%dopt(i) .and. procs(base)%dopt(i)) &
                pc = emit(OP_MOVX, procs(pid)%xpres(i), procs(base)%xpres(i), BANK_LOGICAL, 0, 0, at_line, at_col)
        end do
        pc = emit(OP_CALL, 0, procs(pid)%entry, 0, 0, 0, at_line, at_col)
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0) then
                if (procs(pid)%dintent(i) /= INTENT_IN) &
                    pc = emit(OP_MOVX, procs(base)%xstore(i), procs(pid)%xstore(i), bank_of(procs(pid)%dty(i)), 0, 0, &
                              at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(base)%xstore(i), procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            end if
        end do
        if (.not. procs(pid)%is_sub) then
            if (procs(pid)%rty == TY_DT) then
                do m = 1, dtypes(procs(pid)%rdt)%nleaf
                    if (dtypes(procs(pid)%rdt)%leaves(m)%rank == 0) then
                        pc = emit(OP_MOVX, procs(base)%xrl(m), procs(pid)%xrl(m), &
                                  bank_of(dtypes(procs(pid)%rdt)%leaves(m)%ty), 0, 0, at_line, at_col)
                    else
                        pc = emit(OP_AMOVE, procs(base)%xrl(m), procs(pid)%xrl(m), 0, 0, 0, at_line, at_col)
                    end if
                end do
            else if (procs(pid)%rrank == 0) then
                pc = emit(OP_MOVX, procs(base)%xrstore, procs(pid)%xrstore, bank_of(procs(pid)%rty), 0, 0, at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(base)%xrstore, procs(pid)%xrstore, 0, 0, 0, at_line, at_col)
            end if
        end if
        pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
        if (.not. allocated(stubs)) allocate (stubs(3, 16))
        if (nstubs == size(stubs, 2)) then
            allocate (tmp(3, 2*nstubs))
            tmp(:, 1:nstubs) = stubs(:, 1:nstubs)
            call move_alloc(tmp, stubs)
        end if
        nstubs = nstubs + 1
        stubs(:, nstubs) = [base, pid, entry]
    end function stub

    ! An absent OPTIONAL argument: its presence flag is false and the dummy
    ! is undefined (a scalar) or unallocated (an array).
    subroutine pass_absent(pid, i)
        integer, intent(in) :: pid, i
        integer :: pc
        type(val_t) :: f
        f = logical_const(.false.)
        pc = emit(OP_MOVL, procs(pid)%xpres(i), f%slot, 0, 0, 0, at_line, at_col)
        if (procs(pid)%drank(i) == 0) then
            pc = emit(OP_UNDEF, 0, procs(pid)%xstore(i), bank_of(procs(pid)%dty(i)), 0, 0, at_line, at_col)
        else
            pc = emit(OP_AFREE, 0, procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
        end if
    end subroutine pass_absent

    subroutine pass_present(pid, i)
        integer, intent(in) :: pid, i
        integer :: pc
        type(val_t) :: t
        if (.not. procs(pid)%dopt(i)) return
        t = logical_const(.true.)
        pc = emit(OP_MOVL, procs(pid)%xpres(i), t%slot, 0, 0, 0, at_line, at_col)
    end subroutine pass_present

    ! Actual k is an OPTIONAL dummy of the current procedure, passed on to
    ! OPTIONAL INTENT(IN) dummy i of pid, so its absence is passed on too.
    logical function passes_optional(k, pid, i) result(yes)
        integer, intent(in) :: k, pid, i
        integer :: id
        yes = .false.
        if (nodes(k)%kind /= N_NAME) return
        if (.not. procs(pid)%dopt(i) .or. procs(pid)%dintent(i) /= INTENT_IN) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        if (syms(id)%pres == 0) return
        if (syms(id)%rank /= procs(pid)%drank(i)) &
            call error_at(k, 'argument "'//procs(pid)%dname(i)%s//'" of "'//procs(pid)%name// &
                          '" must have rank '//int_str(int(procs(pid)%drank(i), i8)))
        yes = .true.
    end function passes_optional

    integer function passed_store(k) result(st)
        integer, intent(in) :: k
        integer :: id
        id = lookup(nodes(k)%name)
        st = syms(id)%slot
        if (syms(id)%rank > 0) st = syms(id)%arr
    end function passed_store

    subroutine pass_optional(pid, i, k)
        integer, intent(in) :: pid, i, k
        integer :: id, pc, jf, jend
        id = lookup(nodes(k)%name)
        pc = emit(OP_MOVL, procs(pid)%xpres(i), syms(id)%pres, 0, 0, 0, at_line, at_col)
        if (procs(pid)%drank(i) == 0) then
            ! The value and whether it is defined; an absent value is undefined.
            pc = emit(OP_MOVX, procs(pid)%xstore(i), syms(id)%slot, bank_of(syms(id)%ty), 0, 0, at_line, at_col)
        else
            jf = emit(OP_JMPF, 0, syms(id)%pres, 0, 0, 0, at_line, at_col)
            pc = emit(OP_BIND, procs(pid)%xstore(i), syms(id)%arr, 0, 0, 0, at_line, at_col)
            jend = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jf, prog%nc + 1)
            pc = emit(OP_AFREE, 0, procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            call patch_target(jend, prog%nc + 1)
        end if
    end subroutine pass_optional

    subroutine grow_pending(pid)
        integer, intent(in) :: pid
        integer, allocatable :: tmp(:)
        allocate (tmp(2*size(procs(pid)%pending)))
        tmp(1:procs(pid)%npending) = procs(pid)%pending(1:procs(pid)%npending)
        call move_alloc(tmp, procs(pid)%pending)
    end subroutine grow_pending

    subroutine add_edge(from, to)
        integer, intent(in) :: from, to
        integer, allocatable :: tmp(:, :)
        if (from == 0) return
        if (nedges == size(edges, 2)) then
            allocate (tmp(4, 2*size(edges, 2)))
            tmp(:, 1:nedges) = edges(:, 1:nedges)
            call move_alloc(tmp, edges)
        end if
        nedges = nedges + 1
        edges(:, nedges) = [from, to, at_line, at_col]
    end subroutine add_edge

    ! Drop code after instruction saved (code compiled only for its type or
    ! value), forgetting calls in it that wait for an entry address.
    subroutine truncate_code(saved)
        integer, intent(in) :: saved
        integer :: pid, i, n
        prog%nc = saved
        do pid = 1, nprocs
            n = 0
            do i = 1, procs(pid)%npending
                if (procs(pid)%pending(i) <= saved) then
                    n = n + 1
                    procs(pid)%pending(n) = procs(pid)%pending(i)
                end if
            end do
            procs(pid)%npending = n
        end do
    end subroutine truncate_code

    ! Functions are not recursive: report a call that leads back to its caller.
    subroutine check_recursion()
        integer :: e, p
        logical, allocatable :: seen(:)
        allocate (seen(nprocs))
        do e = 1, nedges
            seen = .false.
            p = edges(1, e)
            if (procs(p)%recursive) cycle
            if (reaches(edges(2, e), p, seen)) then
                if (edges(2, e) == p) then
                    call die(edges(3, e), edges(4, e), kind_word(p)//' "'//procs(p)%name// &
                             '" calls itself, so it must be declared RECURSIVE', EXIT_SOURCE_ERROR)
                end if
                call die(edges(3, e), edges(4, e), kind_word(p)//' "'//procs(p)%name//'" calls itself through "'// &
                         procs(edges(2, e))%name//'", so it must be declared RECURSIVE', EXIT_SOURCE_ERROR)
            end if
        end do
    end subroutine check_recursion

    function kind_word(pid) result(w)
        integer, intent(in) :: pid
        character(:), allocatable :: w
        w = trim(merge('subroutine', 'function  ', procs(pid)%is_sub))
    end function kind_word

    recursive logical function reaches(from, target, seen) result(r)
        integer, intent(in) :: from, target
        logical, intent(inout) :: seen(:)
        integer :: e
        r = from == target
        if (r .or. seen(from)) return
        seen(from) = .true.
        do e = 1, nedges
            if (edges(1, e) == from) then
                r = reaches(edges(2, e), target, seen)
                if (r) return
            end if
        end do
    end function reaches

    ! ------------------------------------------------------------ diagnostics
    subroutine locate(n)
        integer, intent(in) :: n
        at_line = nodes(n)%line
        at_col = nodes(n)%col
    end subroutine locate

    subroutine error(msg)
        character(*), intent(in) :: msg
        call die(at_line, at_col, msg, EXIT_SOURCE_ERROR)
    end subroutine error

    subroutine error_at(n, msg)
        integer, intent(in) :: n
        character(*), intent(in) :: msg
        call die(nodes(n)%line, nodes(n)%col, msg, EXIT_SOURCE_ERROR)
    end subroutine error_at

    function type_name(ty) result(s)
        integer, intent(in) :: ty
        character(:), allocatable :: s
        select case (ty)
        case (TY_I4); s = 'INTEGER(4)'
        case (TY_I8); s = 'INTEGER(8)'
        case (TY_R4); s = 'REAL(4)'
        case (TY_R8); s = 'REAL(8)'
        case (TY_C4); s = 'COMPLEX(4)'
        case (TY_C8); s = 'COMPLEX(8)'
        case (TY_L); s = 'LOGICAL'
        case (TY_STR); s = 'CHARACTER'
        case (TY_DT); s = 'derived type'
        case default; s = 'untyped'
        end select
    end function type_name

    function upper(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: i, c
        r = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('a') .and. c <= iachar('z')) r(i:i) = achar(c - 32)
        end do
    end function upper

    ! ------------------------------------------------------------ types
    logical function is_int(ty)
        integer, intent(in) :: ty
        is_int = ty == TY_I4 .or. ty == TY_I8
    end function is_int

    logical function is_real(ty)
        integer, intent(in) :: ty
        is_real = ty == TY_R4 .or. ty == TY_R8
    end function is_real

    logical function is_complex(ty)
        integer, intent(in) :: ty
        is_complex = ty == TY_C4 .or. ty == TY_C8
    end function is_complex

    logical function is_numeric(ty)
        integer, intent(in) :: ty
        is_numeric = is_int(ty) .or. is_real(ty) .or. is_complex(ty)
    end function is_numeric

    integer function complex_type(k)
        integer, intent(in) :: k
        complex_type = merge(TY_C8, TY_C4, k == 8)
    end function complex_type

    integer function kind_of(ty)
        integer, intent(in) :: ty
        select case (ty)
        case (TY_I8, TY_R8, TY_C8); kind_of = 8
        case (TY_STR); kind_of = 1
        case default; kind_of = 4
        end select
    end function kind_of

    integer function bank_of(ty)
        integer, intent(in) :: ty
        if (is_int(ty)) then
            bank_of = BANK_INT
        else if (is_real(ty)) then
            bank_of = BANK_REAL
        else if (is_complex(ty)) then
            bank_of = BANK_COMPLEX
        else if (ty == TY_STR) then
            bank_of = BANK_CHAR
        else
            bank_of = BANK_LOGICAL
        end if
    end function bank_of

    integer function int_type(k)
        integer, intent(in) :: k
        int_type = merge(TY_I8, TY_I4, k == 8)
    end function int_type

    integer function real_type(k)
        integer, intent(in) :: k
        real_type = merge(TY_R8, TY_R4, k == 8)
    end function real_type

    ! Fortran's result type for mixed numeric operands: the "higher" of the two
    ! in the order INTEGER(4) < INTEGER(8) < REAL(4) < REAL(8).
    ! With a COMPLEX operand the result is COMPLEX, of the larger kind of the
    ! REAL or COMPLEX operands.
    integer function common_type(t1, t2)
        integer, intent(in) :: t1, t2
        integer :: k
        if (is_complex(t1) .or. is_complex(t2)) then
            k = 4
            if (.not. is_int(t1)) k = max(k, kind_of(t1))
            if (.not. is_int(t2)) k = max(k, kind_of(t2))
            common_type = complex_type(k)
        else
            common_type = max(t1, t2)
        end if
    end function common_type

    function temp(ty) result(v)
        integer, intent(in) :: ty
        type(val_t) :: v
        v%ty = ty
        v%slot = new_slot(bank_of(ty), '', .false.)
    end function temp

    recursive function convert(v, ty) result(r)
        type(val_t), intent(in) :: v
        integer, intent(in) :: ty
        type(val_t) :: r
        integer :: pc
        if (v%ty == ty) then
            r = v
            return
        end if
        if (.not. is_numeric(v%ty) .or. .not. is_numeric(ty)) &
            call error('cannot convert '//type_name(v%ty)//' to '//type_name(ty))
        if (is_complex(ty)) then
            r = temp(ty)
            if (is_complex(v%ty)) then
                pc = emit(OP_ZCVT_Z, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
            else if (is_int(v%ty)) then
                pc = emit(OP_ZCVT_I, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
            else
                pc = emit(OP_ZCMPLX, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
            end if
            return
        end if
        if (is_complex(v%ty)) then
            ! The real part, then as for a REAL value.
            r = temp(real_type(kind_of(v%ty)))
            pc = emit(OP_ZREAL, r%slot, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
            r = convert(r, ty)
            return
        end if
        if (is_int(v%ty) .and. is_int(ty)) then
            if (ty == TY_I8) then
                r = val_t(v%slot, TY_I8)      ! same bank, value already exact
                return
            end if
            r = temp(ty)
            pc = emit(OP_CVT_I_I, r%slot, v%slot, 0, 0, 4, at_line, at_col)
        else if (is_int(v%ty)) then
            r = temp(ty)
            pc = emit(OP_CVT_I_R, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
        else if (is_real(ty)) then
            if (ty == TY_R8) then
                r = val_t(v%slot, TY_R8)      ! REAL(4) values are exact in REAL(8)
                return
            end if
            r = temp(ty)
            pc = emit(OP_CVT_R_R, r%slot, v%slot, 0, 0, 4, at_line, at_col)
        else
            r = temp(ty)
            pc = emit(OP_CVT_R_I, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
        end if
    end function convert

    ! ------------------------------------------------------------ symbols
    integer function lookup(name) result(id)
        character(*), intent(in) :: name
        integer :: sc
        sc = cur_scope
        do while (sc > 0)
            do id = nsyms, 1, -1
                if (syms(id)%scope == sc) then
                    if (syms(id)%name == name) return
                end if
            end do
            sc = scopes(sc)%parent
        end do
        id = 0
    end function lookup

    integer function add_symbol(name, ty, slot, is_param) result(id)
        character(*), intent(in) :: name
        integer, intent(in) :: ty, slot
        logical, intent(in) :: is_param
        type(sym_t), allocatable :: tmp(:)
        if (.not. allocated(syms)) allocate (syms(64))
        if (nsyms == size(syms)) then
            allocate (tmp(2*size(syms)))
            tmp(1:nsyms) = syms(1:nsyms)
            call move_alloc(tmp, syms)
        end if
        nsyms = nsyms + 1
        id = nsyms
        syms(id)%name = name
        syms(id)%ty = ty
        syms(id)%slot = slot
        syms(id)%scope = cur_scope
        syms(id)%is_param = is_param
        syms(id)%active_do = .false.
        syms(id)%is_global = in_module .and. cur_proc == 0
    end function add_symbol

    ! For an undeclared name when IMPLICIT NONE is only sfort's default.
    function implicit_hint() result(s)
        character(:), allocatable :: s
        s = ''
        if (.not. scopes(cur_scope)%none_stated) &
            s = ' (sfort assumes IMPLICIT NONE; run with --implicit-typing to allow implicit typing)'
    end function implicit_hint

    ! Resolve a variable reference, applying implicit typing when allowed.
    integer function variable(name) result(id)
        character(*), intent(in) :: name
        integer :: ty, saved
        id = lookup(name)
        if (id > 0) return
        if (scopes(cur_scope)%implicit_none) call error('undeclared variable "'//name//'"'//private_hint(name)//implicit_hint())
        if (const_mode) call error('"'//name//'" is not a named constant')
        ty = implicit_type(name)
        ! Implicitly typed variables belong to the program unit, not to an inner scope.
        saved = cur_scope
        cur_scope = unit_scope
        id = add_symbol(name, ty, new_slot(bank_of(ty), name, .false.), .false.)
        cur_scope = saved
    end function variable

    ! When name is a PRIVATE entity of some module, say so.
    function private_hint(name) result(s)
        character(*), intent(in) :: name
        character(:), allocatable :: s
        integer :: i, id
        s = ''
        do i = 1, nmods
            id = find_in_scope(mods(i)%scope, name)
            if (id > 0) then
                if (syms(id)%is_private) then
                    s = ' ("'//name//'" is PRIVATE in module "'//mods(i)%name//'")'
                    return
                end if
            end if
        end do
    end function private_hint

    integer function implicit_type(name) result(ty)
        character(*), intent(in) :: name
        if (index('ijklmn', name(1:1)) > 0) then
            ty = TY_I4
        else
            ty = TY_R4
        end if
    end function implicit_type

    ! An interface block, generic (with a name, operator or assignment) or
    ! not. Interface bodies describe external procedures.
    subroutine declare_interface(s)
        integer, intent(in) :: s
        integer :: i, k, gid, id, j, saved
        type(generic_t), allocatable :: tmp(:)
        type(name_t), allocatable :: ntmp(:)
        integer, allocatable :: ptmp(:)
        if (nodes(s)%op == 1) then
            ! An abstract interface: a procedure without a body, called only
            ! through dispatch for a DEFERRED binding.
            saved = cur_scope
            do i = 1, nkids(s)
                call declare_function(kid(s, i), saved)
                procs(nprocs)%abstract_iface = .true.
                cur_scope = saved
                unit_scope = saved
            end do
            return
        end if
        call check_interface(s)
        if (nodes(s)%name == '') return
        call locate(s)
        ! The generic: a new one, or more specifics for one of this scope.
        gid = 0
        id = find_in_scope(cur_scope, nodes(s)%name)
        if (id > 0) gid = syms(id)%gen
        if (id > 0 .and. gid == 0) call error('"'//nodes(s)%name//'" is already declared, so it cannot be a '// &
                                              'generic name here')
        if (gid == 0) then
            if (.not. allocated(generics)) allocate (generics(8))
            if (ngenerics == size(generics)) then
                allocate (tmp(2*ngenerics))
                tmp(1:ngenerics) = generics(1:ngenerics)
                call move_alloc(tmp, generics)
            end if
            ngenerics = ngenerics + 1
            gid = ngenerics
            generics(gid)%name = nodes(s)%name
            generics(gid)%scope = cur_scope
            generics(gid)%line = nodes(s)%line
            generics(gid)%col = nodes(s)%col
            allocate (generics(gid)%names(0), generics(gid)%pids(0))
            ! A generic of the same name from a module is extended.
            j = lookup(nodes(s)%name)
            if (j > 0) then
                if (syms(j)%gen > 0) then
                    call resolve_generic(syms(j)%gen)
                    generics(gid)%pids = generics(syms(j)%gen)%pids
                end if
            end if
            id = add_symbol(nodes(s)%name, TY_NONE, 0, .false.)
            syms(id)%gen = gid
        end if
        generics(gid)%resolved = .false.
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_FUNCTION) then
                j = find_in_scope(ext_scope, nodes(k)%name)
                ptmp = [generics(gid)%pids, syms(j)%proc]
                call move_alloc(ptmp, generics(gid)%pids)
            else
                ntmp = [generics(gid)%names, name_t(nodes(k)%name)]
                call move_alloc(ntmp, generics(gid)%names)
            end if
        end do
    end subroutine declare_interface

    ! A generic in the current scope with the specifics of generics g1 and g2.
    integer function merged_generic(g1, g2, name) result(gid)
        integer, intent(in) :: g1, g2
        character(*), intent(in) :: name
        type(generic_t), allocatable :: tmp(:)
        integer :: i
        integer, allocatable :: ptmp(:)
        call resolve_generic(g1)
        call resolve_generic(g2)
        if (ngenerics == size(generics)) then
            allocate (tmp(2*ngenerics))
            tmp(1:ngenerics) = generics(1:ngenerics)
            call move_alloc(tmp, generics)
        end if
        ngenerics = ngenerics + 1
        gid = ngenerics
        generics(gid)%name = name
        generics(gid)%scope = cur_scope
        generics(gid)%resolved = .true.
        allocate (generics(gid)%names(0))
        generics(gid)%pids = generics(g1)%pids
        do i = 1, size(generics(g2)%pids)
            if (any(generics(gid)%pids == generics(g2)%pids(i))) cycle
            ptmp = [generics(gid)%pids, generics(g2)%pids(i)]
            call move_alloc(ptmp, generics(gid)%pids)
        end do
    end function merged_generic

    ! Look up the specific names of generic gid (once its scope's procedures
    ! are declared).
    subroutine resolve_generic(gid)
        integer, intent(in) :: gid
        integer :: i, id, saved, pid
        integer, allocatable :: ptmp(:)
        if (generics(gid)%resolved) return
        saved = cur_scope
        cur_scope = generics(gid)%scope
        do i = 1, size(generics(gid)%names)
            id = lookup(generics(gid)%names(i)%s)
            pid = 0
            if (id > 0) pid = syms(id)%proc
            cur_scope = saved
            if (pid == 0) call die(generics(gid)%line, generics(gid)%col, '"'//generics(gid)%names(i)%s// &
                                   '" in generic interface "'//generics(gid)%name//'" is not a procedure', &
                                   EXIT_SOURCE_ERROR)
            cur_scope = generics(gid)%scope
            if (any(generics(gid)%pids == pid)) cycle
            ptmp = [generics(gid)%pids, pid]
            call move_alloc(ptmp, generics(gid)%pids)
        end do
        cur_scope = saved
        deallocate (generics(gid)%names)
        allocate (generics(gid)%names(0))
        generics(gid)%resolved = .true.
        ! Operators are functions of one or two arguments; assignment is a
        ! subroutine of two.
        do i = 1, size(generics(gid)%pids)
            pid = generics(gid)%pids(i)
            if (generics(gid)%name == 'assignment(=)') then
                if (.not. procs(pid)%is_sub .or. procs(pid)%ono /= 2) &
                    call die(generics(gid)%line, generics(gid)%col, '"'//procs(pid)%name//'" in ASSIGNMENT(=) '// &
                             'must be a subroutine of two arguments', EXIT_SOURCE_ERROR)
            else if (index(generics(gid)%name, 'operator(') == 1) then
                if (procs(pid)%is_sub .or. procs(pid)%ono < 1 .or. procs(pid)%ono > 2) &
                    call die(generics(gid)%line, generics(gid)%col, '"'//procs(pid)%name//'" in '// &
                             generics(gid)%name//' must be a function of one or two arguments', EXIT_SOURCE_ERROR)
            end if
        end do
    end subroutine resolve_generic

    ! The specific procedure of generic gid matching actual arguments args
    ! (by type, kind and rank, as the standard requires), or 0.
    recursive integer function choose_specific(gid, args) result(pid)
        integer, intent(in) :: gid
        integer, intent(in) :: args(:)
        integer :: c
        call resolve_generic(gid)
        do c = 1, size(generics(gid)%pids)
            pid = generics(gid)%pids(c)
            if (specific_matches(pid, args)) return
        end do
        pid = 0
    end function choose_specific

    recursive logical function specific_matches(pid, args) result(ok)
        integer, intent(in) :: pid
        integer, intent(in) :: args(:)
        integer :: no, i, j, a, pos, dt, ty, r, e
        integer, allocatable :: actual(:)
        no = procs(pid)%ono
        ok = .false.
        allocate (actual(no))
        actual = 0
        pos = 0
        do i = 1, size(args)
            a = args(i)
            if (nodes(a)%kind == N_KWARG) then
                j = 0
                do e = 1, no
                    if (procs(pid)%oname(e)%s == nodes(a)%name) j = e
                end do
                if (j == 0) return
                if (actual(j) /= 0) return
                actual(j) = nodes(a)%a
                pos = no + 1
            else
                pos = pos + 1
                if (pos > no) return
                actual(pos) = a
            end if
        end do
        do j = 1, no
            e = procs(pid)%ofirst(j)
            if (actual(j) == 0) then
                if (procs(pid)%odt(j) /= 0) return
                if (.not. procs(pid)%dopt(e)) return
                cycle
            end if
            a = actual(j)
            r = rank_of(a)
            if (r /= procs(pid)%orank(j) .and. .not. (procs(pid)%elemental .and. procs(pid)%orank(j) == 0)) return
            if (procs(pid)%dptr_dt(e) > 0) then
                dt = class_array_dt(a)
                if (dt == 0) then
                    if (.not. is_struct(a, dt)) return
                end if
                if (procs(pid)%dcls(e)) then
                    if (.not. extends_type(dt, procs(pid)%dptr_dt(e))) return
                else if (dt /= procs(pid)%dptr_dt(e)) then
                    return
                end if
            else if (is_struct(a, dt)) then
                if (procs(pid)%odt(j) /= dt) return
            else
                if (procs(pid)%odt(j) /= 0) return
                ty = value_type(a)
                if (ty /= procs(pid)%dty(e)) return
            end if
        end do
        ok = .true.
    end function specific_matches

    ! A hidden name of procedure pid in the current scope (which may not see
    ! the procedure itself, if it is PRIVATE to its module).
    function proc_alias(pid) result(alias)
        integer, intent(in) :: pid
        character(:), allocatable :: alias
        integer :: id, aid, sc
        alias = '$'//procs(pid)%name//'#'//int_str(int(pid, i8))
        if (find_in_scope(cur_scope, alias) > 0) return
        id = find_in_scope(procs(pid)%scope, procs(pid)%name)
        aid = add_symbol(alias, procs(pid)%rty, 0, .false.)
        sc = syms(aid)%scope
        syms(aid) = syms(id)
        syms(aid)%name = alias
        syms(aid)%scope = sc
        syms(aid)%access = 0
        syms(aid)%gen = 0
        syms(aid)%iface = .true.
    end function proc_alias

    ! Calls of generic names, defined operators and defined assignment become
    ! calls of the matching specific procedure (n is rewritten in place).
    recursive subroutine resolve_generic_use(n)
        integer, intent(in) :: n
        integer :: id, pid, dt, a, b, i
        integer, allocatable :: args(:)
        character(:), allocatable :: gname
        select case (nodes(n)%kind)
        case (N_CALL, N_CALL_STMT)
            id = lookup(nodes(n)%name)
            if (id == 0) return
            if (syms(id)%gen == 0) return
            allocate (args(nkids(n)))
            do i = 1, nkids(n)
                args(i) = kid(n, i)
            end do
            pid = choose_specific(syms(id)%gen, args)
            call locate(n)
            if (pid == 0) call error('no specific procedure of generic "'//nodes(n)%name// &
                                     '" matches these arguments')
            nodes(n)%name = proc_alias(pid)
        case (N_BINARY, N_UNARY)
            a = nodes(n)%a
            b = 0
            if (nodes(n)%kind == N_BINARY) b = nodes(n)%b
            if (nodes(n)%op /= OP_DEFINED) then
                ! Only operands of derived type can have a defined meaning
                ! for an intrinsic operator.
                if (.not. is_struct(a, dt)) then
                    if (b == 0) return
                    if (.not. is_struct(b, dt)) return
                end if
                gname = 'operator('//op_symbol_of(nodes(n)%op, b == 0)//')'
            else
                gname = 'operator('//nodes(n)%name//')'
            end if
            id = lookup(gname)
            call locate(n)
            if (b == 0) then
                args = [a]
            else
                args = [a, b]
            end if
            pid = 0
            if (id > 0) then
                if (syms(id)%gen > 0) pid = choose_specific(syms(id)%gen, args)
            end if
            if (pid == 0) then
                if (type_bound_use(n, gname, args)) return
            end if
            call locate(n)
            if (id == 0) then
                if (nodes(n)%op == OP_DEFINED) call error('operator '//nodes(n)%name//' is not defined; it needs '// &
                                                         'an INTERFACE OPERATOR('//nodes(n)%name//') block')
                return
            end if
            if (syms(id)%gen == 0) return
            if (pid == 0) call error('no specific function of '//gname//' matches these operands')
            if (procs(pid)%is_sub) call error(gname//' needs a function')
            nodes(n)%kind = N_CALL
            nodes(n)%name = proc_alias(pid)
            nodes(n)%a = 0
            nodes(n)%b = 0
            nodes(n)%nk = 0
            call add_kid(n, a)
            if (b /= 0) call add_kid(n, b)
        case (N_ASSIGN)
            a = nodes(n)%a
            b = nodes(n)%b
            id = lookup('assignment(=)')
            pid = 0
            if (id > 0) then
                if (syms(id)%gen > 0) pid = choose_specific(syms(id)%gen, [a, b])
            end if
            if (pid == 0) then
                if (type_bound_use(n, 'assignment(=)', [a, b])) return
                return
            end if
            call locate(n)
            if (.not. procs(pid)%is_sub) call error('ASSIGNMENT(=) needs a subroutine')
            nodes(n)%kind = N_CALL_STMT
            nodes(n)%name = proc_alias(pid)
            nodes(n)%a = 0
            nodes(n)%b = 0
            nodes(n)%nk = 0
            call add_kid(n, a)
            call add_kid(n, b)
        end select
    end subroutine resolve_generic_use

    ! An operator or assignment n given by a GENERIC binding of the type of
    ! one of its operands: n becomes the call of that binding, with that
    ! operand as the object (so that the call is dispatched if it is
    ! polymorphic). False if no such binding fits.
    recursive logical function type_bound_use(n, gname, args) result(done)
        integer, intent(in) :: n
        character(*), intent(in) :: gname
        integer, intent(in) :: args(:)
        integer :: i, dt, g, b, pid, j, k, comp
        character(:), allocatable :: bn
        integer, allocatable :: rest(:)
        done = .false.
        if (ntgens_total == 0) return
        do i = 1, size(args)
            if (.not. is_struct(args(i), dt)) cycle
            g = find_tgen(dt, gname)
            if (g == 0) cycle
            rest = [args(1:i - 1), args(i + 1:)]
            bn = choose_tbinding(dt, g, args(i), rest)
            if (len(bn) == 0) cycle
            b = find_binding(dt, bn)
            pid = binding_proc(dt, b)
            ! The object must be the operand at the binding's PASS position.
            j = 1
            if (len(dtypes(dt)%binds(b)%pass_arg) > 0) then
                do k = 1, procs(pid)%ono
                    if (procs(pid)%oname(k)%s == dtypes(dt)%binds(b)%pass_arg) j = k
                end do
            end if
            if (j /= i) cycle
            comp = new_node(N_COMPONENT, nodes(n)%line, nodes(n)%col)
            nodes(comp)%name = bn
            nodes(comp)%a = args(i)
            do k = 1, size(rest)
                call add_kid(comp, rest(k))
            end do
            if (nodes(n)%kind == N_ASSIGN) then
                if (.not. procs(pid)%is_sub) call error_at(n, 'ASSIGNMENT(=) needs a subroutine')
                nodes(n)%kind = N_CALL_STMT
                nodes(n)%name = bn
                nodes(n)%a = comp
                nodes(n)%b = 0
                nodes(n)%nk = 0
            else
                if (procs(pid)%is_sub) call error_at(n, gname//' needs a function')
                nodes(n) = nodes(comp)
            end if
            call canon_tree(n)
            done = .true.
            return
        end do
    end function type_bound_use

    ! The symbol of operator op as written in an OPERATOR(...) interface.
    function op_symbol_of(op, unary) result(t)
        integer, intent(in) :: op
        logical, intent(in) :: unary
        character(:), allocatable :: t
        select case (op)
        case (OP_NOT); t = '.not.'
        case (OP_NEG); t = '-'
        case (OP_PLUS); t = '+'
        case (OP_AND); t = '.and.'
        case (OP_OR); t = '.or.'
        case (OP_EQV); t = '.eqv.'
        case (OP_NEQV); t = '.neqv.'
        case (OP_CONCAT); t = '//'
        case default; t = op_symbol(op)
        end select
        if (unary .and. op == OP_NEG) t = '-'
    end function op_symbol_of

    ! An interface block: each body must describe an external procedure
    ! defined in this file, which is what calls use.
    subroutine check_interface(s)
        integer, intent(in) :: s
        integer :: i, f, id, pid
        character(:), allocatable :: what
        do i = 1, nkids(s)
            f = kid(s, i)
            if (nodes(f)%kind /= N_FUNCTION) cycle
            call locate(f)
            what = trim(merge('subroutine', 'function  ', nodes(f)%op == 1))
            id = find_in_scope(ext_scope, nodes(f)%name)
            pid = 0
            if (id > 0) pid = syms(id)%proc
            if (pid == 0) call error('the interface describes '//what//' "'//nodes(f)%name// &
                                     '", but there is no such external procedure in this file')
            if (procs(pid)%is_sub .neqv. nodes(f)%op == 1) &
                call error('"'//nodes(f)%name//'" is a '//kind_word(pid)//', but its interface describes a '//what)
            call declare_external_here(id, .true.)
            if (nkids(nodes(f)%a) /= procs(pid)%ono) &
                call error('the interface of "'//nodes(f)%name//'" has '//int_str(int(nkids(nodes(f)%a), i8))// &
                           ' arguments, but the '//kind_word(pid)//' has '//int_str(int(procs(pid)%ono, i8)))
        end do
    end subroutine check_interface

    ! DATA: initial values of variables, array elements (constant subscripts)
    ! and implied-DO lists of them, set in the static storage at compile time.
    subroutine gen_data(s)
        integer, intent(in) :: s
        integer :: i, j, objs, vals, nv, iv, left
        integer, allocatable :: vnode(:)
        integer(i8), allocatable :: vrep(:)
        do i = 1, nkids(s)
            objs = nodes(kid(s, i))%a
            vals = nodes(kid(s, i))%b
            nv = nkids(vals)
            allocate (vnode(nv), vrep(nv))
            do j = 1, nv
                if (nodes(kid(vals, j))%kind == N_KWARG) then
                    vrep(j) = const_int(nodes(kid(vals, j))%a)
                    if (vrep(j) < 1) call error_at(kid(vals, j), 'a DATA repeat count must be positive')
                    vnode(j) = nodes(kid(vals, j))%b
                else
                    vrep(j) = 1
                    vnode(j) = kid(vals, j)
                end if
            end do
            iv = 1
            left = int(vrep(1))
            do j = 1, nkids(objs)
                call data_object(kid(objs, j))
            end do
            if (iv <= nv) call error_at(vnode(iv), 'DATA has more values than variables')
            deallocate (vnode, vrep)
        end do
    contains
        ! The next value, as a constant slot of type ty.
        integer function next_value(ty, name, at) result(slot)
            integer, intent(in) :: ty, at
            character(*), intent(in) :: name
            if (iv > nv) call error_at(at, 'DATA has fewer values than variables')
            slot = const_value(vnode(iv), ty, name)
            left = left - 1
            if (left == 0) then
                iv = iv + 1
                if (iv <= nv) left = int(vrep(iv))
            end if
        end function next_value

        recursive subroutine data_object(o)
            integer, intent(in) :: o
            integer :: id, sl, arr, k, dm, saved_scope, cid
            integer(i8) :: n, lin, sub, lo, hi, st, ival
            call locate(o)
            select case (nodes(o)%kind)
            case (N_IMPLIED_DO)
                lo = const_int(nodes(o)%b)
                hi = const_int(nodes(o)%c)
                st = 1
                if (nodes(o)%d /= 0) st = const_int(nodes(o)%d)
                if (st == 0) call error_at(o, 'the step of an implied DO cannot be zero')
                ival = lo
                do while ((st > 0 .and. ival <= hi) .or. (st < 0 .and. ival >= hi))
                    ! The DO variable is a named constant while the items are expanded.
                    saved_scope = cur_scope
                    cur_scope = push_scope(saved_scope)
                    cid = add_symbol(nodes(nodes(o)%a)%name, TY_I8, &
                                     new_slot(BANK_INT, nodes(nodes(o)%a)%name, .true., ival=ival), .true.)
                    do k = 1, nkids(o)
                        call data_object(kid(o, k))
                    end do
                    cur_scope = saved_scope
                    ival = ival + st
                end do
                return
            case (N_NAME, N_CALL)
                continue
            case default
                call error('a DATA object must be a variable, an array element or an implied DO')
            end select
            id = lookup(nodes(o)%name)
            if (id == 0) call error('"'//nodes(o)%name//'" is not declared')
            if (syms(id)%is_param) call error('cannot give PARAMETER "'//syms(id)%name//'" a value with DATA')
            if (syms(id)%proc > 0 .or. syms(id)%is_type) call error('"'//syms(id)%name//'" is not a variable')
            if (syms(id)%ty == TY_DT) call error('DATA for variables of derived type is not supported yet')
            if (syms(id)%is_alloc) call error('an ALLOCATABLE array cannot be given values with DATA')
            if (syms(id)%rank == 0) then
                if (nodes(o)%kind == N_CALL) call error('substrings in DATA are not supported yet')
                sl = next_value(syms(id)%ty, syms(id)%name, o)
                if (syms(id)%ty == TY_STR .and. .not. syms(id)%cdeferred) &
                    prog%cinit(sl)%s = fit_text(prog%cinit(sl)%s, len(prog%cinit(syms(id)%slot)%s))
                call copy_initial(syms(id)%slot, sl, syms(id)%ty)
                return
            end if
            arr = syms(id)%arr
            if (.not. prog%arrays(arr)%is_static) call error('"'//syms(id)%name//'" cannot be given values with DATA')
            n = product(prog%arrays(arr)%ext(1:syms(id)%rank))
            call ensure_init(arr, n, syms(id)%ty)
            if (nodes(o)%kind == N_NAME) then
                do lin = 1, n
                    call set_element(arr, lin, next_value(syms(id)%ty, syms(id)%name, o), syms(id)%ty)
                end do
                return
            end if
            if (nkids(o) /= syms(id)%rank) call error('"'//syms(id)%name//'" needs '// &
                                                     int_str(int(syms(id)%rank, i8))//' subscripts')
            lin = 0
            sub = 1
            do dm = 1, syms(id)%rank
                if (nodes(kid(o, dm))%kind == N_RANGE) call error('array sections in DATA are not supported yet')
                ival = const_int(kid(o, dm))
                call locate(o)
                lo = prog%arrays(arr)%lo(dm)
                if (ival < lo .or. ival > lo + prog%arrays(arr)%ext(dm) - 1) &
                    call error('subscript '//int_str(ival)//' of "'//syms(id)%name//'" is out of bounds in DATA')
                lin = lin + (ival - lo)*sub
                sub = sub*prog%arrays(arr)%ext(dm)
            end do
            call set_element(arr, lin + 1, next_value(syms(id)%ty, syms(id)%name, o), syms(id)%ty)
        end subroutine data_object

        subroutine ensure_init(arr, n, ty)
            integer, intent(in) :: arr, ty
            integer(i8), intent(in) :: n
            integer(i8) :: q
            if (prog%arrays(arr)%has_init) return
            prog%arrays(arr)%has_init = .true.
            select case (bank_of(ty))
            case (BANK_INT); allocate (prog%arrays(arr)%iv(n)); prog%arrays(arr)%iv = 0
            case (BANK_REAL); allocate (prog%arrays(arr)%rv(n)); prog%arrays(arr)%rv = 0
            case (BANK_COMPLEX); allocate (prog%arrays(arr)%zv(n)); prog%arrays(arr)%zv = 0
            case (BANK_CHAR)
                allocate (prog%arrays(arr)%sv(n))
                do q = 1, n
                    prog%arrays(arr)%sv(q)%s = repeat(' ', max(prog%arrays(arr)%clen, 0))
                end do
            case default; allocate (prog%arrays(arr)%lv(n)); prog%arrays(arr)%lv = .false.
            end select
        end subroutine ensure_init

        subroutine set_element(arr, lin, sl, ty)
            integer, intent(in) :: arr, sl, ty
            integer(i8), intent(in) :: lin
            select case (bank_of(ty))
            case (BANK_INT); prog%arrays(arr)%iv(lin) = prog%iinit(sl)
            case (BANK_REAL); prog%arrays(arr)%rv(lin) = prog%rinit(sl)
            case (BANK_COMPLEX); prog%arrays(arr)%zv(lin) = prog%zinit(sl)
            case (BANK_CHAR); prog%arrays(arr)%sv(lin)%s = fit_text(prog%cinit(sl)%s, prog%arrays(arr)%clen)
            case default; prog%arrays(arr)%lv(lin) = prog%linit(sl)
            end select
        end subroutine set_element
    end subroutine gen_data

    ! Whether entity e of declaration s (of type ty) declares the type of an
    ! external function, as in "real :: f" or "real, external :: f", rather
    ! than a variable. The type must agree with the function's.
    logical function external_type_decl(s, e, ty) result(yes)
        integer, intent(in) :: s, e, ty
        integer :: id, pid
        character(:), allocatable :: name
        yes = .false.
        name = nodes(e)%name
        id = find_in_scope(ext_scope, name)
        pid = 0
        if (id > 0) pid = syms(id)%proc
        if (pid == 0) then
            if (iand(int(nodes(s)%ival), DECL_EXTERNAL) /= 0) then
                if (is_dummy_or_result(name)) call error('dummy procedure "'//name//'" needs an explicit '// &
                                                         'interface: declare it with PROCEDURE(interface) or in '// &
                                                         'an interface block (implicit interfaces are not '// &
                                                         'supported yet)')
                call error('"'//name//'" is declared EXTERNAL, but there is no such external function in this file')
            end if
            return
        end if
        if (lookup(name) /= id) return
        if (nodes(e)%a /= 0 .or. nodes(e)%b /= 0 .or. nodes(s)%b /= 0) return
        if (procs(pid)%is_sub) call error('"'//name//'" is an external subroutine, so it has no type')
        if (procs(pid)%rty /= ty) call error('external function "'//name//'" returns '//type_name(procs(pid)%rty)// &
                                             ', not '//type_name(ty))
        call declare_external_here(id, .false.)
        yes = .true.
    end function external_type_decl

    ! The external procedure of symbol id is declared in the current scope
    ! (by a type declaration or an interface), which gives a function its type.
    subroutine declare_external_here(id, iface)
        integer, intent(in) :: id
        logical, intent(in) :: iface
        integer :: aid, sc
        aid = find_in_scope(cur_scope, syms(id)%name)
        if (aid == 0) then
            aid = add_symbol(syms(id)%name, syms(id)%ty, 0, .false.)
            sc = syms(aid)%scope
            syms(aid) = syms(id)
            syms(aid)%scope = sc
        end if
        if (iface) syms(aid)%iface = .true.
    end subroutine declare_external_here

    ! A call of an external procedure that needs an explicit interface
    ! (assumed-shape, ALLOCATABLE or OPTIONAL arguments, an array or
    ! deferred-length result, keyword arguments) without one in scope.
    subroutine check_external_interface(n, pid)
        integer, intent(in) :: n, pid
        integer :: id, i
        character(:), allocatable :: why
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (syms(id)%iface .or. procs(pid)%scope /= ext_scope) return
        if (syms(id)%proc /= pid) return
        why = ''
        if (any(procs(pid)%drank(1:procs(pid)%nd) > 0 .and. procs(pid)%dshape(1:procs(pid)%nd) == 0)) &
            why = 'it has an assumed-shape array argument'
        if (any(procs(pid)%dopt(1:procs(pid)%nd))) why = 'it has an OPTIONAL argument'
        if (any(procs(pid)%dalloc(1:procs(pid)%nd))) why = 'it has an ALLOCATABLE argument'
        if (any(procs(pid)%dpointer(1:procs(pid)%nd)) .or. any(procs(pid)%dptr_dt(1:procs(pid)%nd) > 0)) &
            why = 'it has a POINTER argument'
        if (procs(pid)%rrank > 0) why = 'its result is an array'
        if (procs(pid)%rcdeferred) why = 'its result has deferred length'
        do i = 1, nkids(n)
            if (nodes(kid(n, i))%kind == N_KWARG) why = 'it is called with a keyword argument'
        end do
        if (len(why) > 0) call error_at(n, 'calling '//kind_word(pid)//' "'//procs(pid)%name// &
                                        '" needs an interface block, since '//why)
    end subroutine check_external_interface

    ! A call of external function pid where only the external scope declares
    ! it: as in Fortran, its type must be known here, so it must be declared
    ! (or have its implicit type).
    subroutine check_external_type(n, pid)
        integer, intent(in) :: n, pid
        integer :: id
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (syms(id)%scope /= ext_scope .or. procs(pid)%is_sub) return
        if (scopes(cur_scope)%implicit_none) &
            call error_at(n, 'external function "'//procs(pid)%name//'" has no type here; declare it, as in '// &
                          lower(type_name(procs(pid)%rty))//' :: '//procs(pid)%name//', or give an interface block')
        if (implicit_type(procs(pid)%name) /= procs(pid)%rty) &
            call error_at(n, 'external function "'//procs(pid)%name//'" returns '//type_name(procs(pid)%rty)// &
                          ', but its implicit type here is '//type_name(implicit_type(procs(pid)%name)))
    end subroutine check_external_type

    ! A name given attributes (DIMENSION, PARAMETER, ...) but no type: the
    ! implicit type, unless IMPLICIT NONE is in effect.
    subroutine implicit_decl(s, base, k)
        integer, intent(in) :: s
        integer, intent(out) :: base, k
        integer :: ty
        character(:), allocatable :: name
        name = nodes(kid(s, 1))%name
        call locate(kid(s, 1))
        if (scopes(cur_scope)%implicit_none) &
            call error('"'//name//'" has no type; declare it with a type'//implicit_hint())
        ty = implicit_type(name)
        k = 4
        if (is_int(ty)) then
            base = BASE_INTEGER
        else
            base = BASE_REAL
        end if
    end subroutine implicit_decl

    ! ------------------------------------------------------------ declarations
    subroutine declare(s)
        integer, intent(in) :: s
        integer :: base, k, ty, i, e, id, slot, shape, pc
        logical :: is_param, is_alloc
        character(:), allocatable :: name
        if (nodes(s)%op == BASE_DERIVED) then
            call declare_dt(s)
            return
        end if
        if (nodes(s)%op == BASE_PROCEDURE) then
            call declare_procvar(s)
            return
        end if
        base = nodes(s)%op
        ! EXTERNAL name, without a type: nothing to declare here.
        if (base == BASE_IMPLICIT .and. iand(int(nodes(s)%ival), DECL_EXTERNAL) /= 0) return
        if (base == BASE_IMPLICIT) then
            call implicit_decl(s, base, k)
            if (base == BASE_DERIVED) return
        end if
        select case (base)
        case (BASE_DOUBLE, BASE_DCOMPLEX); k = 8
        case (BASE_CHARACTER); k = 1
        case default; k = 4
        end select
        if (nodes(s)%a /= 0) k = int(const_int(nodes(s)%a))
        if (nodes(s)%op == BASE_IMPLICIT) k = merge(8, 4, base == BASE_DOUBLE)
        call locate(s)
        select case (base)
        case (BASE_CHARACTER)
            if (k /= 1) call error('CHARACTER kind '//int_str(int(k, i8))//' is not supported (use 1)')
            ty = TY_STR
        case (BASE_INTEGER)
            if (k /= 4 .and. k /= 8) call error('INTEGER kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
            ty = int_type(k)
        case (BASE_REAL, BASE_DOUBLE)
            if (k /= 4 .and. k /= 8) call error('REAL kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
            ty = real_type(k)
        case (BASE_COMPLEX, BASE_DCOMPLEX)
            if (k /= 4 .and. k /= 8) call error('COMPLEX kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
            ty = complex_type(k)
        case default
            if (k /= 4) call error('LOGICAL kind '//int_str(int(k, i8))//' is not supported (use 4)')
            ty = TY_L
        end select
        is_param = iand(int(nodes(s)%ival), DECL_PARAMETER) /= 0
        is_alloc = iand(int(nodes(s)%ival), DECL_ALLOCATABLE) /= 0
        call char_length(s, is_param, is_alloc)
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            name = nodes(e)%name
            ! A function's arguments and result were declared with its signature.
            if (is_dummy_or_result(name)) cycle
            if (external_type_decl(s, e, ty)) cycle
            if (iand(int(nodes(s)%ival), DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                call error('"'//name//'" is not a dummy argument, so it cannot have INTENT')
            if (iand(int(nodes(s)%ival), DECL_OPTIONAL) /= 0) &
                call error('"'//name//'" is not a dummy argument, so it cannot be OPTIONAL')
            id = lookup(name)
            if (id > 0) then
                if (syms(id)%scope == cur_scope) call error('"'//name//'" is already declared')
            end if
            ! A local with an initializer or SAVE keeps its value between calls
            ! (only in an impure procedure).
            static_decl = cur_proc == 0 .or. is_param .or. iand(int(nodes(s)%ival), DECL_SAVE) /= 0 .or. &
                          nodes(e)%a /= 0
            if (cur_proc > 0 .and. .not. is_param .and. static_decl) then
                if (procs(cur_proc)%recursive) &
                    call error('local variable "'//name//'" of recursive '//kind_word(cur_proc)//' "'// &
                               procs(cur_proc)%name//'" cannot have an initializer or SAVE yet')
            end if
            if (in_pure() .and. .not. is_param .and. (nodes(e)%a /= 0 .or. iand(int(nodes(s)%ival), DECL_SAVE) /= 0)) &
                call error('local variable "'//name//'" of '//unit_name()//' cannot have an initializer or SAVE, '// &
                           'which would keep its value between calls')
            shape = nodes(e)%b
            if (shape == 0) shape = nodes(s)%b
            if (iand(int(nodes(s)%ival), DECL_POINTER) /= 0) then
                if (in_pure() .and. static_decl .and. cur_proc > 0) &
                    call error('local variable "'//name//'" of '//unit_name()//' cannot have an initializer or SAVE')
                call declare_pointer(e, name, ty, shape, decl_clen, int(nodes(s)%ival))
                call set_access(name, int(nodes(s)%ival))
                call set_protected(name, int(nodes(s)%ival))
                cycle
            end if
            if (shape /= 0) then
                call declare_array(e, name, ty, shape, is_param, is_alloc)
                call set_access(name, int(nodes(s)%ival))
                call set_protected(name, int(nodes(s)%ival))
                cycle
            end if
            if (ty == TY_STR .and. len_is_star .and. .not. is_param) &
                call error('only a PARAMETER or a dummy argument can have an assumed length (len=*); "'// &
                           name//'" is neither')
            if (is_alloc .and. .not. (ty == TY_STR .and. len_is_colon)) &
                call error('ALLOCATABLE scalars are not supported yet; "'//name//'" needs a shape such as (:)')
            if (nodes(e)%a /= 0) then
                slot = const_value(nodes(e)%a, ty, name)
                ! A CHARACTER constant takes the declared length (or its own for len=*).
                if (ty == TY_STR .and. decl_clen >= 0) &
                    prog%cinit(slot)%s = fit_text(prog%cinit(slot)%s, decl_clen)
            else if (ty == TY_STR) then
                slot = new_slot(BANK_CHAR, name, .false., sval=repeat(' ', max(decl_clen, 0)))
                if (.not. static_decl) then
                    if (decl_len_node /= 0) then
                        call init_length(slot, decl_len_node)
                    else
                        pc = emit(OP_UNDEF, 0, slot, BANK_CHAR, 0, 0, at_line, at_col)
                    end if
                end if
            else
                slot = new_slot(bank_of(ty), name, .false.)
                ! Locals of a function are undefined on every entry.
                if (.not. static_decl) pc = emit(OP_UNDEF, 0, slot, bank_of(ty), 0, 0, at_line, at_col)
            end if
            id = add_symbol(name, ty, slot, is_param)
            syms(id)%cdeferred = ty == TY_STR .and. len_is_colon
            call set_access(name, int(nodes(s)%ival))
            call set_protected(name, int(nodes(s)%ival))
        end do
        if (iand(int(nodes(s)%ival), DECL_TARGET) /= 0) then
            do i = 1, nkids(s)
                id = find_in_scope(cur_scope, nodes(kid(s, i))%name)
                if (id > 0) syms(id)%is_target = .true.
            end do
        end if
    end subroutine declare

    ! The CHARACTER length of declaration s, into decl_clen and friends. A
    ! constant length is evaluated now; in a procedure a length that depends
    ! on the arguments is computed on entry (decl_len_node).
    subroutine char_length(s, is_param, is_alloc)
        integer, intent(in) :: s
        logical, intent(in) :: is_param, is_alloc
        integer(i8) :: n
        decl_clen = 1
        decl_len_node = 0
        len_is_star = iand(int(nodes(s)%ival), DECL_LEN_STAR) /= 0
        len_is_colon = iand(int(nodes(s)%ival), DECL_LEN_COLON) /= 0
        if (nodes(s)%op /= BASE_CHARACTER) return
        call locate(s)
        if (len_is_colon) then
            if (.not. is_alloc) call error('a CHARACTER entity of deferred length (len=:) must be ALLOCATABLE')
            decl_clen = -1
        else if (len_is_star) then
            ! Checked per entity: only PARAMETERs and dummy arguments may have it.
            decl_clen = -1
        else if (nodes(s)%c /= 0) then
            if (cur_proc > 0 .and. .not. is_param .and. iand(int(nodes(s)%ival), DECL_SAVE) == 0) then
                decl_clen = -1
                decl_len_node = nodes(s)%c
            else
                n = const_int(nodes(s)%c)
                call locate(s)
                if (n > 100000000_i8) call error('the CHARACTER length is too large')
                decl_clen = int(max(n, 0_i8))
            end if
        end if
    end subroutine char_length

    ! On entry to a procedure, CHARACTER slot gets the length given by
    ! expression len_node, as blanks (still undefined).
    subroutine init_length(slot, len_node)
        integer, intent(in) :: slot, len_node
        integer :: pc
        type(val_t) :: v
        v = gen_expr(len_node)
        if (.not. is_int(v%ty)) call error_at(len_node, 'a CHARACTER length must be INTEGER')
        pc = emit(OP_CINIT, slot, v%slot, 0, 0, 0, at_line, at_col)
    end subroutine init_length

    function fit_text(s, n) result(r)
        character(*), intent(in) :: s
        integer, intent(in) :: n
        character(:), allocatable :: r
        if (n >= len(s)) then
            r = s//repeat(' ', n - len(s))
        else
            r = s(1:n)
        end if
    end function fit_text

    ! A PROTECTED attribute: the variable (and, for a structure, its
    ! components) cannot be changed outside its module.
    subroutine set_protected(name, attrs)
        character(*), intent(in) :: name
        integer, intent(in) :: attrs
        integer :: id, m, dt, lid
        if (iand(attrs, DECL_PROTECTED) == 0) return
        if (.not. in_module) call error('the PROTECTED attribute is only allowed in a module')
        id = find_in_scope(cur_scope, name)
        if (syms(id)%is_param) call error('a PARAMETER cannot be PROTECTED')
        syms(id)%protected_decl = .true.
        if (syms(id)%ty == TY_DT) then
            dt = syms(id)%dt
            do m = 1, dtypes(dt)%nleaf
                lid = find_in_scope(cur_scope, name//'%'//dtypes(dt)%leaves(m)%path)
                if (lid > 0) syms(lid)%protected_decl = .true.
            end do
        end if
    end subroutine set_protected

    ! A PUBLIC or PRIVATE attribute, valid only in a module.
    subroutine set_access(name, attrs)
        character(*), intent(in) :: name
        integer, intent(in) :: attrs
        integer :: id
        if (iand(attrs, DECL_PUBLIC + DECL_PRIVATE) == 0) return
        if (.not. in_module) call error('PUBLIC and PRIVATE attributes are only allowed in a module')
        id = find_in_scope(cur_scope, name)
        syms(id)%access = merge(2, 1, iand(attrs, DECL_PRIVATE) /= 0)
    end subroutine set_access

    subroutine declare_array(e, name, ty, shape, is_param, is_alloc)
        integer, intent(in) :: e, ty, shape
        character(*), intent(in) :: name
        logical, intent(in) :: is_param, is_alloc
        integer :: r, dm, spec, ndeferred, nimplied, arr, id, pc
        integer(i8) :: lo, hi
        type(val_t) :: lv
        r = nkids(shape)
        call locate(e)
        if (r > MAX_RANK) call error('array "'//name//'" has rank '//int_str(int(r, i8))//'; the maximum is 15')
        ndeferred = 0
        nimplied = 0
        do dm = 1, r
            spec = kid(shape, dm)
            if (nodes(spec)%kind == N_RANGE) then
                if (nodes(spec)%ival == 1) then
                    nimplied = nimplied + 1
                    if (nodes(spec)%a /= 0) call error_at(spec, 'lower bounds of implied-shape arrays are not supported yet')
                else if (nodes(spec)%a == 0 .and. nodes(spec)%b == 0) then
                    ndeferred = ndeferred + 1
                else if (nodes(spec)%b == 0) then
                    call error_at(spec, 'array "'//name//'" has assumed shape, which only a dummy argument can have')
                end if
            end if
        end do
        arr = new_array(name, r)
        prog%arrays(arr)%bank = bank_of(ty)
        prog%arrays(arr)%kind = kind_of(ty)
        if (ty == TY_STR) then
            prog%arrays(arr)%clen = decl_clen
            if (decl_len_node /= 0) then
                ! The element length of a local array, computed on entry.
                lv = gen_expr(decl_len_node)
                if (.not. is_int(lv%ty)) call error_at(decl_len_node, 'a CHARACTER length must be INTEGER')
                pc = emit(OP_ACLEN, arr, lv%slot, 0, 0, 0, at_line, at_col)
            end if
        end if
        if (is_alloc) then
            if (ndeferred /= r) call error('ALLOCATABLE array "'//name//'" must have a deferred shape, such as (:)')
            if (nodes(e)%a /= 0) call error('ALLOCATABLE array "'//name//'" cannot have an initializer')
            if (is_param) call error('a PARAMETER cannot be ALLOCATABLE')
            prog%arrays(arr)%is_allocatable = .true.
            if (.not. static_decl) call emit_afree(arr)
        else if (ndeferred > 0) then
            call error('array "'//name//'" with a deferred shape (:) must be ALLOCATABLE')
        else if (nimplied > 0) then
            if (.not. is_param) call error('implied-shape array "'//name//'" must be a PARAMETER')
            if (nimplied /= r) call error('every bound of implied-shape array "'//name//'" must be "*"')
        else if (.not. static_decl) then
            ! A local array of a function: allocated on entry, so its bounds
            ! may depend on the arguments.
            call allocate_automatic(arr, shape, name)
        else
            do dm = 1, r
                spec = kid(shape, dm)
                if (nodes(spec)%kind == N_RANGE) then
                    lo = const_int(nodes(spec)%a)
                    hi = const_int(nodes(spec)%b)
                else
                    lo = 1
                    hi = const_int(spec)
                end if
                prog%arrays(arr)%lo(dm) = lo
                prog%arrays(arr)%ext(dm) = max(hi - lo + 1, 0_i8)
            end do
            prog%arrays(arr)%is_static = .true.
        end if
        call locate(e)
        if (nodes(e)%a /= 0) call init_array(arr, ty, r, nodes(e)%a, name, nimplied > 0)
        id = add_symbol(name, ty, 0, is_param)
        syms(id)%rank = r
        syms(id)%arr = arr
        syms(id)%is_alloc = is_alloc
    end subroutine declare_array

    subroutine emit_afree(arr)
        integer, intent(in) :: arr
        integer :: pc
        pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
    end subroutine emit_afree

    ! Evaluate the initializer of an array at compile time and keep its values.
    subroutine init_array(arr, ty, r, rhs, name, implied)
        integer, intent(in) :: arr, ty, r, rhs
        character(*), intent(in) :: name
        logical, intent(in) :: implied
        integer :: saved, pc, saved_loop, saved_idx
        integer(i8) :: n
        logical :: saved_mode
        saved = prog%nc
        saved_mode = const_mode
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        const_mode = .true.
        prog%arrays(arr)%has_init = .true.
        if (implied) prog%arrays(arr)%is_allocatable = .true.
        call assign_whole_array(arr, ty, r, implied, rhs, name)
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call vm_run(saved + 1, .true.)
        n = arrs(arr)%n
        if (arrs(arr)%ndef < n) call error_at(rhs, 'internal error: initializer of "'//name//'" left elements undefined')
        prog%arrays(arr)%lo(1:r) = arrs(arr)%lo(1:r)
        prog%arrays(arr)%ext(1:r) = arrs(arr)%ext(1:r)
        select case (bank_of(ty))
        case (BANK_INT); prog%arrays(arr)%iv = arrs(arr)%iv(1:n)
        case (BANK_REAL); prog%arrays(arr)%rv = arrs(arr)%rv(1:n)
        case (BANK_COMPLEX); prog%arrays(arr)%zv = arrs(arr)%zv(1:n)
        case (BANK_CHAR)
            prog%arrays(arr)%sv = arrs(arr)%sv(1:n)
            ! len=*: the elements' length is that of the initializer.
            if (prog%arrays(arr)%clen < 0 .and. n > 0) prog%arrays(arr)%clen = len(arrs(arr)%sv(1)%s)
        case default; prog%arrays(arr)%lv = arrs(arr)%lv(1:n)
        end select
        if (implied) then
            prog%arrays(arr)%is_allocatable = .false.
            prog%arrays(arr)%is_static = .true.
        end if
        call truncate_code(saved)
        const_mode = saved_mode
        cur_loop = saved_loop
        cur_idx = saved_idx
    end subroutine init_array

    ! ------------------------------------------------------------ constant evaluation
    ! Compile expression n converted to type ty, run it, and return a new
    ! defined slot holding the result. The generated code is discarded.
    recursive integer function const_value(n, ty, name) result(slot)
        integer, intent(in) :: n, ty
        character(*), intent(in) :: name
        integer :: saved, pc, saved_loop
        logical :: saved_mode
        type(val_t) :: v
        saved = prog%nc
        saved_mode = const_mode
        saved_loop = cur_loop
        cur_loop = 0
        const_mode = .true.
        call locate(n)
        if (rank_of(n) > 0) call error_at(n, 'an array cannot initialize the scalar "'//name//'"')
        v = gen_expr(n)
        if ((ty == TY_STR) .neqv. (v%ty == TY_STR)) &
            call error_at(n, 'cannot initialize '//type_name(ty)//' "'//name//'" with a '//type_name(v%ty)//' value')
        if (ty == TY_L .neqv. v%ty == TY_L) &
            call error_at(n, 'cannot initialize '//type_name(ty)//' "'//name//'" with a '//type_name(v%ty)//' value')
        v = convert(v, ty)
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call vm_run(saved + 1, .true.)
        select case (bank_of(ty))
        case (BANK_INT)
            slot = new_slot(BANK_INT, name, .true., ival=ib(v%slot))
        case (BANK_REAL)
            slot = new_slot(BANK_REAL, name, .true., rval=rb(v%slot))
        case (BANK_COMPLEX)
            slot = new_slot(BANK_COMPLEX, name, .true., zval=zb(v%slot))
        case (BANK_CHAR)
            slot = new_slot(BANK_CHAR, name, .true., sval=cb(v%slot)%s)
        case default
            slot = new_slot(BANK_LOGICAL, name, .true., lval=lb(v%slot))
        end select
        call truncate_code(saved)
        const_mode = saved_mode
        cur_loop = saved_loop
    end function const_value

    recursive integer(i8) function const_int(n) result(value)
        integer, intent(in) :: n
        integer :: saved, pc, saved_loop
        logical :: saved_mode
        type(val_t) :: v
        saved = prog%nc
        saved_mode = const_mode
        saved_loop = cur_loop
        cur_loop = 0
        const_mode = .true.
        call locate(n)
        v = gen_expr(n)
        if (.not. is_int(v%ty)) call error_at(n, 'a constant INTEGER expression is required here')
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call vm_run(saved + 1, .true.)
        value = ib(v%slot)
        call truncate_code(saved)
        const_mode = saved_mode
        cur_loop = saved_loop
    end function const_int

    function constant_int(value, ty) result(v)
        integer(i8), intent(in) :: value
        integer, intent(in) :: ty
        type(val_t) :: v
        v%ty = ty
        v%slot = new_slot(BANK_INT, '', .true., ival=value)
    end function constant_int

    function constant_real(value, ty) result(v)
        real(dp), intent(in) :: value
        integer, intent(in) :: ty
        type(val_t) :: v
        v%ty = ty
        if (is_complex(ty)) then
            v%slot = new_slot(BANK_COMPLEX, '', .true., zval=cmplx(value, 0.0_dp, dp))
        else
            v%slot = new_slot(BANK_REAL, '', .true., rval=value)
        end if
    end function constant_real

    ! ------------------------------------------------------------ statements
    ! A statement; afterwards the function results it made are finalized.
    recursive subroutine gen_stmt(s)
        integer, intent(in) :: s
        integer :: mark
        mark = npend_fin
        user_assign = nodes(s)%kind == N_ASSIGN .and. nfinals_total > 0
        call gen_stmt1(s)
        user_assign = .false.
        if (npend_fin > mark) call flush_results(mark)
    end subroutine gen_stmt

    recursive subroutine gen_stmt1(s)
        integer, intent(in) :: s
        integer :: id
        call locate(s)
        if (nodes(s)%label /= 0) call define_label(s)
        call canon_tree(s)
        if (nodes(s)%kind /= N_ASSIGN) user_assign = .false.
        call grow_prep()
        select case (nodes(s)%kind)
        case (N_GOTO, N_ARITH_IF)
            call gen_goto(s)
        case (N_BLOCK)
            call gen_block_construct(s)
        case (N_SELECT_TYPE)
            call gen_select_type(s)
        case (N_PTR_ASSIGN)
            if (in_pure()) call check_pure_pointer(nodes(s)%a)
            call gen_ptr_assign(nodes(s)%a, nodes(s)%b)
        case (N_NULLIFY)
            call gen_nullify(s)
        case (N_ASSOCIATE)
            call gen_associate(s)
        case (N_ASSIGN)
            call gen_assign(s)
        case (N_IF)
            call gen_if(s)
        case (N_DO)
            call gen_do(s)
        case (N_DO_WHILE, N_DO_FOREVER)
            call gen_loop(s)
        case (N_SELECT)
            call gen_select(s)
        case (N_WHERE)
            call gen_where(s)
        case (N_EXIT, N_CYCLE)
            call gen_exit_cycle(s)
        case (N_READ)
            if (in_pure()) then
                if (nodes(s)%b == 0) call error('READ from standard input is not allowed in '//unit_name())
                if (.not. is_char_designator(nodes(s)%b)) call error('READ from a unit is not allowed in '//unit_name())
            end if
            call gen_read(s)
        case (N_PRINT)
            ! An internal WRITE (to a CHARACTER variable) is allowed in a pure procedure.
            if (in_pure()) then
                if (nodes(s)%b == 0) call error('PRINT is not allowed in '//unit_name())
                if (.not. is_char_designator(nodes(s)%b)) call error('WRITE to a unit is not allowed in '//unit_name())
            end if
            call gen_print(s)
        case (N_IOCTL)
            if (in_pure()) call error(upper(nodes(s)%name)//' is not allowed in '//unit_name())
            call gen_ioctl(s)
        case (N_DATA)
            ! Initial values, set at compile time wherever the statement is.
            call gen_data(s)
        case (N_STOP)
            if (in_pure() .and. nodes(s)%ival /= 1) call error('STOP is not allowed in '//unit_name()//'; ERROR STOP is')
            call gen_stop(s)
        case (N_CALL_STMT)
            id = lookup(nodes(s)%name)
            if (id > 0) then
                if (syms(id)%proc == 0) call error('"'//nodes(s)%name//'" is not a subroutine')
                if (.not. procs(syms(id)%proc)%is_sub) &
                    call error('"'//nodes(s)%name//'" is a function; use it in an expression, not with CALL')
                if (procs(syms(id)%proc)%elemental .and. has_array_arg(s)) then
                    call gen_elemental_call(s)
                else
                    call gen_sub_call(s, syms(id)%proc)
                end if
            else
                if (in_pure() .and. nodes(s)%name /= 'move_alloc') &
                    call error('"'//nodes(s)%name//'" is not pure, so '//unit_name()//' cannot call it')
                call gen_call_stmt(s)
            end if
        case (N_RETURN)
            if (cur_proc == 0) call error('RETURN is only allowed in a function')
            call emit_return()
        case (N_USE)
            call error('USE statements must come first')
        case (N_ACCESS)
            call error('PUBLIC and PRIVATE statements are only allowed in a module, before CONTAINS')
        case (N_ALLOCATE, N_DEALLOCATE)
            call gen_allocate(s)
        case (N_CONTINUE)
            continue
        case (N_DECL)
            call error('declarations must come before executable statements')
        case (N_IMPLICIT_NONE)
            call error('IMPLICIT NONE must come before other declarations')
        case default
            call error('internal error: unexpected statement node')
        end select
    end subroutine gen_stmt1

    recursive subroutine gen_block(parent)
        integer, intent(in) :: parent
        integer :: i
        if (blk_depth == size(blk_stack)) call error('blocks are nested too deeply')
        blk_count = blk_count + 1
        blk_depth = blk_depth + 1
        blk_stack(blk_depth) = blk_count
        do i = 1, nkids(parent)
            call gen_stmt(kid(parent, i))
        end do
        blk_depth = blk_depth - 1
    end subroutine gen_block

    ! ------------------------------------------------------------ SELECT TYPE
    ! The dynamic type of the selector's object selects a block: TYPE IS for
    ! that type, else CLASS IS for the most extended type it extends, else
    ! CLASS DEFAULT. In the block the associate name (or the selector's
    ! name) is the object, with the guard's type.
    recursive subroutine gen_select_type(s)
        integer, intent(in) :: s
        integer :: h, sdt, hid, g, i, pc, t, best, depth, bd, ndone, k, an_node, jskip, gt, k2
        integer :: ends(512), nend, jumps(512), njump
        integer, allocatable :: order(:)
        logical :: poly, used(256), anysel
        type(val_t) :: tid, c, cv, aval
        character(:), allocatable :: an
        call locate(s)
        anysel = is_any_node(nodes(s)%a)
        if (anysel) then
            h = nodes(s)%a
            sdt = 0
            poly = .true.
        else
            h = dt_handle(nodes(s)%a, sdt, poly)
        end if
        if (class_array_dt(nodes(s)%a) /= 0) &
            call error_at(nodes(s)%a, 'SELECT TYPE of a whole CLASS array is not supported yet; select an element')
        if (h == 0 .or. .not. poly) call error_at(nodes(s)%a, 'the selector of SELECT TYPE must be polymorphic (CLASS)')
        if (nkids(s) > size(used)) call error('too many guards in SELECT TYPE')
        an = ''
        if (nodes(s)%c /= 0) then
            an = nodes(nodes(s)%c)%name
        else if (nodes(nodes(s)%a)%kind == N_NAME) then
            an = nodes(nodes(s)%a)%name
        end if
        ! The handle, fixed now, and the dynamic type.
        hid = hidden_handle()
        if (anysel) then
            ! CLASS(*): the value is type * ANY_SHIFT + the object.
            aval = gen_expr(h)
            call locate(s)
            cv = constant_int(ANY_SHIFT, TY_I8)
            tid = temp(TY_I8)
            pc = emit(OP_IDIV, tid%slot, aval%slot, cv%slot, 0, 8, at_line, at_col)
            pc = emit(OP_IMOD, syms(hid)%slot, aval%slot, cv%slot, 0, 8, at_line, at_col)
        else
            call emit_assignment(name_node_of(hid), h)
            t = new_node(N_CALL, at_line, at_col)
            nodes(t)%name = tid_name(sdt)
            call add_kid(t, name_node_of(hid))
            tid = gen_expr(t)
        end if
        call locate(s)
        c = temp(TY_L)
        nend = 0
        do i = 1, nkids(s)
            g = kid(s, i)
            if (nodes(g)%op == 3) cycle
            call locate(g)
            gt = guard_type(g)
            if (gt > 0 .and. any(wrapper == gt) .and. .not. anysel) &
                call error_at(g, 'an intrinsic type in a type guard needs a CLASS(*) selector')
            if (gt > 0 .and. any(wrapper == gt) .and. nodes(g)%op == 2) &
                call error_at(g, 'CLASS IS needs a derived type')
            if (.not. anysel) then
                if (.not. extends_type(gt, sdt)) call error_at(g, dt_name(gt)//' does not extend '//dt_name(sdt))
            end if
            do k = 1, i - 1
                if (nodes(kid(s, k))%op == nodes(g)%op .and. nodes(kid(s, k))%op /= 3) then
                    if (guard_type(kid(s, k)) == gt) call error_at(g, 'this type guard is given twice')
                end if
                if (nodes(kid(s, k))%op == 3 .and. nodes(g)%op == 3) &
                    call error_at(g, 'this type guard is given twice')
            end do
        end do
        ! The order of the tests: TYPE IS, then CLASS IS from the most extended.
        allocate (order(nkids(s)))
        ndone = 0
        used = .false.
        do i = 1, nkids(s)
            if (nodes(kid(s, i))%op == 1) then
                ndone = ndone + 1
                order(ndone) = i
                used(i) = .true.
            end if
        end do
        do
            best = 0
            bd = -1
            do i = 1, nkids(s)
                if (used(i) .or. nodes(kid(s, i))%op /= 2) cycle
                depth = 0
                t = guard_type(kid(s, i))
                do while (dtypes(t)%parent /= 0)
                    depth = depth + 1
                    t = dtypes(t)%parent
                end do
                if (depth > bd) then
                    bd = depth
                    best = i
                end if
            end do
            if (best == 0) exit
            ndone = ndone + 1
            order(ndone) = best
            used(best) = .true.
        end do
        do i = 1, nkids(s)
            if (.not. used(i)) then
                ndone = ndone + 1
                order(ndone) = i
            end if
        end do
        do k = 1, ndone
            g = kid(s, order(k))
            call locate(g)
            njump = 0
            jskip = 0
            if (nodes(g)%op /= 3) then
                gt = guard_type(g)
                do t = 1, ndtypes
                    if (nodes(g)%op == 1 .and. t /= gt) cycle
                    if (nodes(g)%op == 2 .and. .not. extends_type(t, gt)) cycle
                    cv = constant_int(int(t, i8), TY_I8)
                    pc = emit(OP_IEQ, c%slot, tid%slot, cv%slot, 0, 0, at_line, at_col)
                    njump = njump + 1
                    jumps(njump) = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
                end do
                jskip = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                do i = 1, njump
                    call patch_target(jumps(i), prog%nc + 1)
                end do
            else
                gt = sdt
            end if
            ! The block, with the associate name of the guard's type.
            an_node = cur_scope
            cur_scope = push_scope(an_node)
            if (len(an) > 0) then
                if (anysel .and. nodes(g)%op == 3) then
                    ! CLASS DEFAULT of a CLASS(*) selector: still CLASS(*).
                    k2 = add_symbol(an, TY_I8, aval%slot, .false.)
                    syms(k2)%is_any = .true.
                else if (any(wrapper == gt)) then
                    call intrinsic_guard_name(an, gt, hid)
                else
                    call guard_name(an, gt, nodes(g)%op /= 1, hid)
                end if
            end if
            call gen_block(g)
            cur_scope = an_node
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
        end do
        do i = 1, nend
            call patch_target(ends(i), prog%nc + 1)
        end do
    contains
        ! The type of guard gg (a wrapper type for an intrinsic type).
        integer function guard_type(gg) result(gty)
            integer, intent(in) :: gg
            integer :: bt, ity
            if (nodes(gg)%name(1:1) /= '$') then
                gty = find_type(nodes(gg)%name)
                return
            end if
            select case (nodes(gg)%name)
            case ('$integer'); bt = BASE_INTEGER
            case ('$real'); bt = BASE_REAL
            case ('$doubleprecision'); bt = BASE_DOUBLE
            case ('$complex'); bt = BASE_COMPLEX
            case ('$logical'); bt = BASE_LOGICAL
            case default; bt = BASE_CHARACTER
            end select
            if (bt == BASE_CHARACTER) then
                ity = TY_STR
            else
                ity = base_type(bt, nodes(gg)%a)
            end if
            gty = wrapper(ity)
        end function guard_type

        ! In TYPE IS (an intrinsic type): the name is the value itself, a
        ! scalar pointer to the wrapper object's component.
        subroutine intrinsic_guard_name(name, w, hsym)
            character(*), intent(in) :: name
            integer, intent(in) :: w, hsym
            integer :: arr, id2, col, ipc
            type(val_t) :: one, idx
            arr = new_array(name, 1)
            call set_array_type(arr, dtypes(w)%leaves(1)%ty)
            if (dtypes(w)%leaves(1)%ty == TY_STR) prog%arrays(arr)%clen = -1
            prog%arrays(arr)%is_pointer = .true.
            id2 = add_symbol(name, dtypes(w)%leaves(1)%ty, 0, .false.)
            syms(id2)%rank = 1
            syms(id2)%arr = arr
            syms(id2)%is_pointer = .true.
            syms(id2)%ptr_scalar = .true.
            col = lookup(heap_name(w)//'%v')
            one = constant_int(1_i8, TY_I8)
            idx = temp(TY_I8)
            ipc = emit(OP_ISUB, idx%slot, syms(hsym)%slot, one%slot, 0, 8, at_line, at_col)
            ipc = emit(OP_PASSOC_ELEM, arr, syms(col)%arr, idx%slot, 0, 0, at_line, at_col)
        end subroutine intrinsic_guard_name

        subroutine guard_name(name, t, is_poly, hsym)
            character(*), intent(in) :: name
            integer, intent(in) :: t, hsym
            logical, intent(in) :: is_poly
            integer :: id2
            id2 = add_symbol(name, TY_DT, syms(hsym)%slot, .false.)
            syms(id2)%dt = t
            syms(id2)%ptr_dt = t
            syms(id2)%is_class = is_poly
            id2 = add_symbol(name//'$h', TY_I8, syms(hsym)%slot, .false.)
            syms(id2)%ptr_dt = t
            syms(id2)%intent_in = .true.
        end subroutine guard_name
    end subroutine gen_select_type

    ! ------------------------------------------------------------ pointers
    ! A POINTER entity: an array entry with no storage of its own until it is
    ! associated (a scalar pointer is an array of one element).
    subroutine declare_pointer(e, name, ty, shape, clen, attrs)
        integer, intent(in) :: e, ty, shape, clen, attrs
        character(*), intent(in) :: name
        integer :: r, dm, spec, arr, id, pc
        r = 0
        if (shape /= 0) then
            r = nkids(shape)
            do dm = 1, r
                spec = kid(shape, dm)
                if (nodes(spec)%kind /= N_RANGE .or. nodes(spec)%a /= 0 .or. nodes(spec)%b /= 0 .or. &
                    nodes(spec)%ival /= 0) &
                    call error_at(e, 'POINTER array "'//name//'" must have a deferred shape, such as (:)')
            end do
        end if
        if (iand(attrs, DECL_ALLOCATABLE + DECL_PARAMETER + DECL_TARGET) /= 0) &
            call error_at(e, 'a POINTER cannot also be ALLOCATABLE, a PARAMETER or a TARGET')
        if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) &
            call error_at(e, 'a pointer is initialized with "=> null()"')
        arr = new_array(name, max(r, 1))
        call set_array_type(arr, ty)
        if (ty == TY_STR) prog%arrays(arr)%clen = clen
        prog%arrays(arr)%is_pointer = .true.
        if (.not. static_decl) pc = emit(OP_PNULLIFY, 0, arr, 0, 0, 0, at_line, at_col)
        id = add_symbol(name, ty, 0, .false.)
        syms(id)%rank = max(r, 1)
        syms(id)%arr = arr
        syms(id)%is_pointer = .true.
        syms(id)%ptr_scalar = r == 0
    end subroutine declare_pointer

    subroutine check_pure_pointer(t)
        integer, intent(in) :: t
        integer :: id
        id = pointer_of(t)
        if (id > 0) call check_not_intent_in(id)
    end subroutine check_pure_pointer

    ! t => v: v is null(), a pointer, or a variable (or element, contiguous
    ! section or component) with the TARGET attribute.
    recursive subroutine gen_ptr_assign(t, v)
        integer, intent(in) :: t, v
        integer :: id, vid, pc, idx, r, hd, hdt
        type(subs_t) :: ss
        call locate(t)
        if (nodes(t)%kind == N_NAME .or. nodes(t)%kind == N_CALL) then
            id = lookup(nodes(t)%name)
            if (id > 0) then
                if (syms(id)%ppc_iface > 0) then
                    ! A procedure pointer component (its leaf).
                    call emit_assignment(t, proc_value(v, ppc_proc(syms(id)%ppc_iface), &
                                                       '"'//nodes(t)%name//'"'))
                    return
                end if
            end if
        end if
        if (nodes(t)%kind == N_NAME) then
            id = lookup(nodes(t)%name)
            if (id > 0) then
                if (syms(id)%pslot > 0) then
                    ! A procedure pointer: the number of the procedure.
                    if (.not. syms(id)%is_pointer) call error('"'//nodes(t)%name//'" is not a procedure pointer')
                    if (syms(lookup(nodes(t)%name//'$pv'))%intent_in) &
                        call error('cannot change the association of INTENT(IN) pointer "'//nodes(t)%name//'"')
                    if (syms(id)%is_protected) &
                        call error('"'//syms(id)%name//'" is PROTECTED, so only its module can change it')
                    vid = proc_value(v, syms(id)%proc, '"'//nodes(t)%name//'"')
                    hd = new_node(N_NAME, nodes(t)%line, nodes(t)%col)
                    nodes(hd)%name = nodes(t)%name//'$pv'
                    call emit_assignment(hd, vid)
                    return
                end if
            end if
        end if
        hd = dt_handle(t, hdt)
        if (hd /= 0) then
            call gen_dt_ptr_assign(hd, hdt, v)
            return
        end if
        id = pointer_of(t)
        if (id == 0) call error('the left side of => must be a pointer')
        if (syms(id)%intent_in) call error('cannot change the association of INTENT(IN) pointer "'// &
                                           syms(id)%name//'"')
        if (syms(id)%is_protected) call error('"'//syms(id)%name//'" is PROTECTED, so only its module can change it')
        call locate(v)
        if (nodes(v)%kind == N_CALL .and. nodes(v)%name == 'null') then
            if (nkids(v) /= 0) call error('null() with an argument is not supported yet')
            pc = emit(OP_PNULLIFY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
            return
        end if
        if (nodes(v)%kind /= N_NAME .and. nodes(v)%kind /= N_CALL) &
            call error('the target of => must be a variable, a pointer or null()')
        vid = lookup(nodes(v)%name)
        if (vid == 0) call error('"'//nodes(v)%name//'" is not declared')
        if (syms(vid)%proc > 0) call error('pointers to functions (results) are not supported yet')
        if (syms(vid)%is_param) call error('a PARAMETER cannot be a pointer target')
        if (syms(vid)%ty == TY_DT) call error('pointers to derived types are not supported yet')
        if (syms(vid)%ty /= syms(id)%ty) call error('pointer "'//syms(id)%name//'" is '//type_name(syms(id)%ty)// &
                                                    ', but its target is '//type_name(syms(vid)%ty))
        if (.not. (syms(vid)%is_pointer .or. syms(vid)%is_target .or. syms(vid)%intent_in .or. &
                   is_dummy_symbol(vid))) &
            call error('"'//syms(vid)%name//'" needs the TARGET attribute to be the target of a pointer')
        if (syms(vid)%is_pointer .and. (nodes(v)%kind == N_NAME .or. nodes(v)%ival == -1)) then
            if (syms(vid)%ptr_scalar .neqv. syms(id)%ptr_scalar .or. syms(vid)%rank /= syms(id)%rank) &
                call error('pointer "'//syms(id)%name//'" and pointer "'//syms(vid)%name//'" differ in rank')
            pc = emit(OP_PASSOC, syms(id)%arr, syms(vid)%arr, 0, 0, 0, at_line, at_col)
            return
        end if
        if (nodes(v)%kind == N_NAME) then
            if (syms(vid)%rank == 0) then
                if (.not. syms(id)%ptr_scalar) call error('array pointer "'//syms(id)%name// &
                                                          '" needs an array target')
                pc = emit(OP_PASSOC_SLOT, syms(id)%arr, syms(vid)%slot, bank_of(syms(vid)%ty), 0, 0, at_line, at_col)
            else
                if (syms(id)%ptr_scalar .or. syms(vid)%rank /= syms(id)%rank) &
                    call error('pointer "'//syms(id)%name//'" and its target differ in rank')
                pc = emit(OP_PASSOC, syms(id)%arr, syms(vid)%arr, 0, 0, 0, at_line, at_col)
            end if
            return
        end if
        if (syms(vid)%rank == 0) call error('substrings as pointer targets are not supported yet')
        r = rank_of(v)
        if (r == 0) then
            if (.not. syms(id)%ptr_scalar) call error('array pointer "'//syms(id)%name//'" needs an array target')
            idx = gen_index(v, vid)
            pc = emit(OP_PASSOC_ELEM, syms(id)%arr, syms(vid)%arr, idx, 0, 0, at_line, at_col)
        else
            if (syms(id)%ptr_scalar .or. r /= syms(id)%rank) &
                call error('pointer "'//syms(id)%name//'" and its target differ in rank')
            ss = eval_subscripts(v, vid)
            call locate(v)
            call emit_section(syms(vid)%arr, ss)
            pc = emit(OP_PASSOC_SEC, syms(id)%arr, 0, 0, 0, 0, at_line, at_col)
        end if
    end subroutine gen_ptr_assign

    logical function is_dummy_symbol(id)
        integer, intent(in) :: id
        integer :: i
        is_dummy_symbol = .false.
        if (cur_proc == 0) return
        do i = 1, procs(cur_proc)%nd
            if (procs(cur_proc)%dname(i)%s == syms(id)%name) is_dummy_symbol = .true.
        end do
    end function is_dummy_symbol

    recursive subroutine gen_nullify(s)
        integer, intent(in) :: s
        integer :: i, id, pc, h, hdt, z
        do i = 1, nkids(s)
            call locate(kid(s, i))
            h = dt_handle(kid(s, i), hdt)
            if (nodes(kid(s, i))%kind == N_NAME .or. nodes(kid(s, i))%kind == N_CALL) then
                id = lookup(nodes(kid(s, i))%name)
                if (id > 0) then
                    if (syms(id)%pslot > 0 .or. syms(id)%ppc_iface > 0) then
                        z = new_node(N_CALL, nodes(kid(s, i))%line, nodes(kid(s, i))%col)
                        nodes(z)%name = 'null'
                        call gen_ptr_assign(kid(s, i), z)
                        cycle
                    end if
                end if
            end if
            if (h /= 0) then
                z = new_node(N_INT, nodes(kid(s, i))%line, nodes(kid(s, i))%col)
                nodes(z)%name = '0'
                call emit_assignment(h, z)
                cycle
            end if
            id = pointer_of(kid(s, i))
            if (id == 0) call error('NULLIFY takes pointers')
            if (syms(id)%intent_in) call error('cannot nullify INTENT(IN) pointer "'//syms(id)%name//'"')
            pc = emit(OP_PNULLIFY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
        end do
    end subroutine gen_nullify

    ! ASSOCIATED(pointer [, target]).
    recursive function gen_associated(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        integer :: p, t, id, tid, pc, idx, h, hdt, ht, tdt
        type(val_t) :: x, y, z, c
        if (nkids(n) < 1 .or. nkids(n) > 2) call error_at(n, 'ASSOCIATED requires 1 or 2 arguments')
        p = kid(n, 1)
        if (nodes(p)%kind == N_KWARG) p = nodes(p)%a
        if (nodes(p)%kind == N_COMPONENT) then
            call canon_tree(p)
            p = canon_leaf(p)
        end if
        if (nodes(p)%kind == N_NAME .or. nodes(p)%kind == N_CALL) then
            id = lookup(nodes(p)%name)
            if (id > 0) then
                if (syms(id)%pslot > 0 .or. syms(id)%ppc_iface > 0) then
                    ! A procedure pointer: its number is not 0, or that of the target.
                    if (syms(id)%pslot > 0) then
                        h = new_node(N_NAME, nodes(p)%line, nodes(p)%col)
                        nodes(h)%name = nodes(p)%name//'$pv'
                    else
                        h = p
                    end if
                    x = gen_expr(h)
                    call locate(n)
                    if (nkids(n) == 2) then
                        t = kid(n, 2)
                        if (nodes(t)%kind == N_KWARG) t = nodes(t)%a
                        if (syms(id)%pslot > 0) then
                            y = gen_expr(proc_value(t, syms(id)%proc, 'the target in ASSOCIATED'))
                        else
                            y = gen_expr(proc_value(t, ppc_proc(syms(id)%ppc_iface), 'the target in ASSOCIATED'))
                        end if
                        call locate(n)
                        c = temp(TY_L)
                        z = constant_int(0_i8, TY_I8)
                        v = temp(TY_L)
                        pc = emit(OP_IEQ, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
                        pc = emit(OP_INE, c%slot, x%slot, z%slot, 0, 0, at_line, at_col)
                        idx = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
                        y = logical_const(.false.)
                        pc = emit(OP_MOVL, v%slot, y%slot, 0, 0, 0, at_line, at_col)
                        call patch_target(idx, prog%nc + 1)
                    else
                        z = constant_int(0_i8, TY_I8)
                        v = temp(TY_L)
                        pc = emit(OP_INE, v%slot, x%slot, z%slot, 0, 0, at_line, at_col)
                    end if
                    return
                end if
            end if
        end if
        h = dt_handle(p, hdt)
        if (is_any_node(p)) h = p
        if (h /= 0) then
            ! A handle other than 0, or equal to the other pointer's.
            x = gen_expr(h)
            call locate(n)
            if (nkids(n) == 1) then
                y = constant_int(0_i8, x%ty)
                v = temp(TY_L)
                pc = emit(OP_INE, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
                return
            end if
            t = kid(n, 2)
            if (nodes(t)%kind == N_KWARG) t = nodes(t)%a
            ht = dt_handle(t, tdt)
            if (ht == 0) call error_at(t, 'the TARGET argument of ASSOCIATED must be a pointer to '//dt_name(hdt))
            y = gen_expr(ht)
            z = constant_int(0_i8, x%ty)
            call locate(n)
            v = temp(TY_L)
            c = temp(TY_L)
            ! Equal handles, and not null.
            pc = emit(OP_IEQ, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
            pc = emit(OP_INE, c%slot, x%slot, z%slot, 0, 0, at_line, at_col)
            pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            idx = emit(OP_MOVL, v%slot, c%slot, 0, 0, 0, at_line, at_col)
            call patch_target(pc, prog%nc + 1)
            return
        end if
        id = pointer_of(p)
        if (id == 0) call error_at(p, 'the first argument of ASSOCIATED must be a pointer')
        v = temp(TY_L)
        call locate(n)
        if (nkids(n) == 1) then
            pc = emit(OP_ALLOCATED, v%slot, syms(id)%arr, 0, 0, 0, at_line, at_col)
            return
        end if
        t = kid(n, 2)
        if (nodes(t)%kind == N_KWARG) t = nodes(t)%a
        tid = 0
        if (nodes(t)%kind == N_NAME .or. nodes(t)%kind == N_CALL) tid = lookup(nodes(t)%name)
        if (tid == 0) call error_at(t, 'the TARGET argument of ASSOCIATED must be a variable or a pointer')
        if (syms(tid)%ty /= syms(id)%ty) call error_at(t, 'the arguments of ASSOCIATED must have the same type')
        call locate(n)
        if (syms(tid)%is_pointer .or. (nodes(t)%kind == N_NAME .and. syms(tid)%rank > 0)) then
            pc = emit(OP_PASSOC_TEST, v%slot, syms(id)%arr, syms(tid)%arr, 0, 1, at_line, at_col)
        else if (nodes(t)%kind == N_NAME) then
            pc = emit(OP_PASSOC_TEST, v%slot, syms(id)%arr, syms(tid)%slot, bank_of(syms(tid)%ty), 2, at_line, at_col)
        else
            if (rank_of(t) > 0) call error_at(t, 'a section as the TARGET of ASSOCIATED is not supported yet')
            idx = gen_index(t, tid)
            call locate(n)
            pc = emit(OP_PASSOC_TEST, v%slot, syms(id)%arr, syms(tid)%arr, idx, 3, at_line, at_col)
        end if
    end function gen_associated

    ! ------------------------------------------------------------ BLOCK and ASSOCIATE
    ! BLOCK: a scope inside the program unit. Its variables become undefined
    ! (allocatable ones unallocated) on each entry, as declare() emits; an
    ! allocatable one is deallocated on leaving.
    recursive subroutine gen_block_construct(s)
        integer, intent(in) :: s
        integer :: saved, sc, i, k, exit_target, pc, first, fmark
        saved = cur_scope
        sc = push_scope(saved)
        cur_scope = sc
        call push_construct(nodes(s)%name, .false.)
        fmark = nfinloc
        fin_blocks = fin_blocks + 1
        first = nkids(s) + 1
        do i = 1, nkids(s)
            k = kid(s, i)
            call locate(k)
            select case (nodes(k)%kind)
            case (N_DECL); call declare(k)
            case (N_TYPEDEF); call compile_typedef(k)
            case (N_USE); call import_use(k)
            case (N_DATA); call gen_data(k)
            case (N_IMPLICIT_NONE); call error('IMPLICIT statements are not allowed in a BLOCK')
            case (N_ACCESS); call error('PUBLIC and PRIVATE statements are not allowed in a BLOCK')
            case (N_INTERFACE); call declare_interface(k)
            case default
                first = i
                exit
            end select
        end do
        call enter_block()
        do i = first, nkids(s)
            call gen_stmt(kid(s, i))
        end do
        blk_depth = blk_depth - 1
        exit_target = prog%nc + 1
        call locate(s)
        if (nfinloc > fmark) call finalize_locals(fmark)
        nfinloc = fmark
        fin_blocks = fin_blocks - 1
        do i = 1, nsyms
            if (syms(i)%scope == sc .and. syms(i)%is_alloc .and. syms(i)%arr > 0 .and. .not. syms(i)%is_param) &
                pc = emit(OP_AFREE, 0, syms(i)%arr, 0, 0, 0, at_line, at_col)
        end do
        call pop_construct(0, exit_target)
        cur_scope = saved
    end subroutine gen_block_construct

    subroutine enter_block()
        if (blk_depth == size(blk_stack)) call error('blocks are nested too deeply')
        blk_count = blk_count + 1
        blk_depth = blk_depth + 1
        blk_stack(blk_depth) = blk_count
    end subroutine enter_block

    ! ASSOCIATE: a name for a whole variable (or component) is an alias of it;
    ! one for an array element, a section or a substring is a copy, made with
    ! the subscripts evaluated on entry and copied back on leaving; one for
    ! an expression is a value that cannot be changed.
    recursive subroutine gen_associate(s)
        integer, intent(in) :: s
        integer :: saved, sc, i, j, k, sel, list, id, exit_target, nback, base, dt
        integer, allocatable :: back_sel(:), back_name(:)
        character(:), allocatable :: an
        logical :: definable
        list = nodes(s)%a
        saved = cur_scope
        sc = push_scope(saved)
        cur_scope = sc
        call push_construct(nodes(s)%name, .false.)
        allocate (back_sel(nkids(list)), back_name(nkids(list)))
        nback = 0
        do i = 1, nkids(list)
            k = kid(list, i)
            an = nodes(k)%name
            sel = nodes(k)%a
            call locate(k)
            do j = 1, i - 1
                if (nodes(kid(list, j))%name == an) call error('associate name "'//an//'" is given twice')
            end do
            if (nodes(sel)%kind == N_NAME) then
                id = lookup(nodes(sel)%name)
                if (id > 0) then
                    if (syms(id)%proc == 0 .and. .not. syms(id)%is_type .and. .not. syms(id)%is_param .and. &
                        syms(id)%ty /= TY_NONE) then
                        call alias_symbol(an, id)
                        cycle
                    end if
                end if
            end if
            base = designator_base(sel)
            if (base > 0) then
                ! A part of a variable: a copy, with subscripts fixed now.
                call freeze_subscripts(sel)
                definable = .not. (syms(base)%intent_in .or. syms(base)%is_param .or. syms(base)%is_protected)
                call copy_into(an, sel, .not. definable)
                if (definable) then
                    nback = nback + 1
                    back_sel(nback) = sel
                    back_name(nback) = k
                end if
            else
                call copy_into(an, sel, .true.)
            end if
        end do
        call enter_block()
        do i = 1, nkids(s)
            call gen_stmt(kid(s, i))
        end do
        blk_depth = blk_depth - 1
        exit_target = prog%nc + 1
        do i = 1, nback
            call locate(back_name(i))
            j = new_node(N_NAME, nodes(back_name(i))%line, nodes(back_name(i))%col)
            nodes(j)%name = nodes(back_name(i))%name
            if (is_struct(back_sel(i), dt)) then
                call emit_assignment(back_sel(i), j)
            else
                call emit_assignment(back_sel(i), j)
            end if
        end do
        call pop_construct(0, exit_target)
        cur_scope = saved
    end subroutine gen_associate

    ! An associate name for whole variable id (and, for a structure, its leaves).
    subroutine alias_symbol(an, id)
        character(*), intent(in) :: an
        integer, intent(in) :: id
        integer :: aid, sc, m, lid
        character(:), allocatable :: old
        old = syms(id)%name
        aid = add_symbol(an, syms(id)%ty, 0, .false.)
        sc = syms(aid)%scope
        syms(aid) = syms(id)
        syms(aid)%name = an
        syms(aid)%scope = sc
        syms(aid)%is_alloc = .false.
        syms(aid)%access = 0
        if (syms(id)%ty /= TY_DT) return
        do m = 1, dtypes(syms(id)%dt)%nleaf
            lid = lookup(old//'%'//dtypes(syms(id)%dt)%leaves(m)%path)
            if (lid == 0) cycle
            aid = add_symbol(an//'%'//dtypes(syms(id)%dt)%leaves(m)%path, syms(lid)%ty, 0, .false.)
            sc = syms(aid)%scope
            syms(aid) = syms(lid)
            syms(aid)%name = an//'%'//dtypes(syms(id)%dt)%leaves(m)%path
            syms(aid)%scope = sc
            syms(aid)%is_alloc = dtypes(syms(id)%dt)%leaves(m)%alloc
        end do
    end subroutine alias_symbol

    ! The variable of designator n (an element, section or substring of it), or 0.
    recursive integer function designator_base(n) result(id)
        integer, intent(in) :: n
        id = 0
        select case (nodes(n)%kind)
        case (N_CALL)
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%proc > 0 .or. syms(id)%is_type .or. syms(id)%is_param) id = 0
            end if
            if (id > 0) then
                if (syms(id)%rank == 0 .and. syms(id)%ty /= TY_STR) id = 0
            end if
        case (N_SUBSTR)
            id = designator_base(nodes(n)%a)
        end select
    end function designator_base

    ! Replace the subscripts of designator n by hidden variables holding
    ! their values now.
    recursive subroutine freeze_subscripts(n)
        integer, intent(in) :: n
        integer :: i, k
        if (nodes(n)%kind == N_SUBSTR) then
            call freeze_subscripts(nodes(n)%a)
            call freeze_range(nodes(n)%b)
            return
        end if
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind == N_RANGE) then
                call freeze_range(k)
            else
                if (rank_of(k) > 0) call error_at(k, 'vector subscripts in an ASSOCIATE selector are not supported yet')
                nodes(n)%kids(i) = frozen(k)
            end if
        end do
    contains
        recursive subroutine freeze_range(r)
            integer, intent(in) :: r
            if (nodes(r)%a /= 0) nodes(r)%a = frozen(nodes(r)%a)
            if (nodes(r)%b /= 0) nodes(r)%b = frozen(nodes(r)%b)
            if (nodes(r)%c /= 0) nodes(r)%c = frozen(nodes(r)%c)
        end subroutine freeze_range
    end subroutine freeze_subscripts

    recursive integer function frozen(e) result(h)
        integer, intent(in) :: e
        integer :: id
        type(val_t) :: v
        integer :: pc
        if (nodes(e)%kind == N_INT) then
            h = e
            return
        end if
        v = gen_expr(e)
        call locate(e)
        if (.not. is_int(v%ty)) call error_at(e, 'subscripts must be INTEGER, not '//type_name(v%ty))
        nhidden = nhidden + 1
        id = add_symbol('$k'//int_str(int(nhidden, i8)), v%ty, new_slot(BANK_INT, '', .false.), .false.)
        pc = emit(OP_MOVI, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        h = new_node(N_NAME, nodes(e)%line, nodes(e)%col)
        nodes(h)%name = syms(id)%name
    end function frozen

    ! Associate name an becomes a variable holding the value of sel now; it
    ! cannot be changed if readonly.
    recursive subroutine copy_into(an, sel, readonly)
        character(*), intent(in) :: an
        integer, intent(in) :: sel
        logical, intent(in) :: readonly
        integer :: ty, r, id, arr, pc, dt, t
        r = rank_of(sel)
        if (is_struct(sel, dt)) then
            if (r > 0) call error_at(sel, 'associating a name with an array of derived type is not supported yet')
            call declare_dt_var(an, dt, 0, .false.)
            id = lookup(an)
        else
            ty = value_type(sel)
            call locate(sel)
            if (ty == TY_NONE .or. ty == TY_DT) call error_at(sel, 'this cannot be associated with a name')
            if (r == 0) then
                id = add_symbol(an, ty, new_slot(bank_of(ty), an, .false., sval=''), .false.)
                syms(id)%cdeferred = ty == TY_STR
            else
                arr = new_array(an, r)
                call set_array_type(arr, ty)
                prog%arrays(arr)%is_allocatable = .true.
                if (ty == TY_STR) prog%arrays(arr)%clen = -1
                id = add_symbol(an, ty, 0, .false.)
                syms(id)%rank = r
                syms(id)%arr = arr
                syms(id)%is_alloc = .true.
                pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
            end if
        end if
        t = new_node(N_NAME, nodes(sel)%line, nodes(sel)%col)
        nodes(t)%name = an
        call emit_assignment(t, sel)
        if (r > 0) syms(id)%is_alloc = .false.
        syms(id)%assoc_value = readonly
    end subroutine copy_into

    ! ------------------------------------------------------------ statement labels
    subroutine begin_labels()
        if (.not. allocated(labels)) allocate (labels(16), branches(16))
        nlabels = 0
        nbranches = 0
        blk_depth = 0
    end subroutine begin_labels

    subroutine define_label(s)
        integer, intent(in) :: s
        integer :: i
        type(label_t), allocatable :: tmp(:)
        do i = 1, nlabels
            if (labels(i)%num == nodes(s)%label) &
                call error_at(s, 'label '//int_str(int(nodes(s)%label, i8))//' is defined twice')
        end do
        if (nlabels == size(labels)) then
            allocate (tmp(2*nlabels))
            tmp(1:nlabels) = labels(1:nlabels)
            call move_alloc(tmp, labels)
        end if
        nlabels = nlabels + 1
        labels(nlabels) = here(nodes(s)%label, prog%nc + 1, s)
    end subroutine define_label

    function here(num, pc, n) result(l)
        integer, intent(in) :: num, pc, n
        type(label_t) :: l
        l%num = num
        l%pc = pc
        l%depth = blk_depth
        l%path = blk_stack(1:blk_depth)
        l%line = nodes(n)%line
        l%col = nodes(n)%col
    end function here

    ! The jump instruction at pc goes to label num (patched when the unit ends).
    subroutine branch_to(num, pc, n)
        integer, intent(in) :: num, pc, n
        type(label_t), allocatable :: tmp(:)
        if (nbranches == size(branches)) then
            allocate (tmp(2*nbranches))
            tmp(1:nbranches) = branches(1:nbranches)
            call move_alloc(tmp, branches)
        end if
        nbranches = nbranches + 1
        branches(nbranches) = here(num, pc, n)
    end subroutine branch_to

    subroutine resolve_labels()
        integer :: b, i, j
        do b = 1, nbranches
            j = 0
            do i = 1, nlabels
                if (labels(i)%num == branches(b)%num) j = i
            end do
            if (j == 0) call die(branches(b)%line, branches(b)%col, 'no statement has the label '// &
                                 int_str(int(branches(b)%num, i8)), EXIT_SOURCE_ERROR)
            if (labels(j)%depth > branches(b)%depth) call into_block()
            if (any(labels(j)%path(1:labels(j)%depth) /= branches(b)%path(1:labels(j)%depth))) call into_block()
            call patch_target(branches(b)%pc, labels(j)%pc)
        end do
        nlabels = 0
        nbranches = 0
    contains
        subroutine into_block()
            call die(branches(b)%line, branches(b)%col, 'the branch to label '//int_str(int(branches(b)%num, i8))// &
                     ' goes into a block (DO, IF, SELECT CASE, BLOCK or ASSOCIATE) from outside it', EXIT_SOURCE_ERROR)
        end subroutine into_block
    end subroutine resolve_labels

    ! GO TO, computed GO TO and arithmetic IF.
    recursive subroutine gen_goto(s)
        integer, intent(in) :: s
        integer :: pc, i
        type(val_t) :: v, c, z
        call locate(s)
        if (nodes(s)%kind == N_ARITH_IF) then
            if (rank_of(nodes(s)%a) > 0) call error_at(nodes(s)%a, 'the expression of an arithmetic IF must be a scalar')
            v = gen_expr(nodes(s)%a)
            if (.not. (is_int(v%ty) .or. is_real(v%ty))) &
                call error_at(nodes(s)%a, 'the expression of an arithmetic IF must be INTEGER or REAL')
            call locate(s)
            z = convert(constant_int(0_i8, TY_I4), v%ty)
            c = temp(TY_L)
            pc = emit(compare_op(OP_LT, is_int(v%ty)), c%slot, v%slot, z%slot, 0, 0, at_line, at_col)
            pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(kid(s, 1))%ival), pc, s)
            pc = emit(compare_op(OP_EQ, is_int(v%ty)), c%slot, v%slot, z%slot, 0, 0, at_line, at_col)
            pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(kid(s, 2))%ival), pc, s)
            pc = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(kid(s, 3))%ival), pc, s)
            return
        end if
        if (nodes(s)%op == 0) then
            pc = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(s)%ival), pc, s)
            return
        end if
        ! Computed GO TO: the k-th label, or the next statement if k is out of range.
        if (rank_of(nodes(s)%a) > 0) call error_at(nodes(s)%a, 'the expression of a computed GO TO must be a scalar')
        v = gen_expr(nodes(s)%a)
        if (.not. is_int(v%ty)) call error_at(nodes(s)%a, 'the expression of a computed GO TO must be INTEGER')
        call locate(s)
        c = temp(TY_L)
        do i = 1, nkids(s)
            z = convert(constant_int(int(i, i8), TY_I8), v%ty)
            pc = emit(OP_IEQ, c%slot, v%slot, z%slot, 0, 0, at_line, at_col)
            pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(kid(s, i))%ival), pc, s)
        end do
    end subroutine gen_goto

    ! After a READ or WRITE with END=, ERR= or EOR=: branch on the status in
    ! slot ios. Without IOSTAT= (user is false), a condition with no label
    ! stops the program as it would have.
    subroutine gen_io_branches(s, ios, user, reading)
        integer, intent(in) :: s, ios
        logical, intent(in) :: user, reading
        integer :: lend, lerr, leor, i, pc, j
        type(val_t) :: c, z
        lend = 0
        lerr = 0
        leor = 0
        do i = 1, nkids(nodes(s)%branches)
            select case (nodes(kid(nodes(s)%branches, i))%name)
            case ('end'); lend = int(nodes(kid(nodes(s)%branches, i))%ival)
            case ('err'); lerr = int(nodes(kid(nodes(s)%branches, i))%ival)
            case default; leor = int(nodes(kid(nodes(s)%branches, i))%ival)
            end select
        end do
        if (leor /= 0) then
            if (nodes(s)%d == 0) call error_at(s, 'EOR= needs ADVANCE="NO"')
        end if
        c = temp(TY_L)
        call test(OP_IEQ, -1_i8, lend)
        call test(OP_IEQ, -2_i8, leor)
        call test(OP_IGT, 0_i8, lerr)
    contains
        subroutine test(op, value, lbl)
            integer, intent(in) :: op, lbl
            integer(i8), intent(in) :: value
            if (lbl == 0 .and. (user .or. .not. reading)) return
            z = constant_int(value, TY_I4)
            pc = emit(op, c%slot, ios, z%slot, 0, 0, at_line, at_col)
            if (lbl /= 0) then
                pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
                call branch_to(lbl, pc, s)
            else
                j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
                pc = emit(OP_IORAISE, 0, 0, 0, 0, 0, at_line, at_col)
                call patch_target(j, prog%nc + 1)
            end if
        end subroutine test
    end subroutine gen_io_branches

    ! Whether the last instruction, emitted after pc0, computes temporary t
    ! (INTEGER or REAL bank) with an operation that reads its operands before
    ! writing its result, and nothing else since pc0 refers to t; if so, it
    ! is changed to write slot dest instead, saving a move.
    logical function retarget(pc0, t, dest, bank) result(ok)
        integer, intent(in) :: pc0, t, dest, bank
        integer :: i, n
        ok = .false.
        n = prog%nc
        if (n <= pc0 .or. t == dest .or. t == 0) return
        if (prog%d(n) /= t) return
        select case (bank)
        case (BANK_INT)
            select case (prog%op(n))
            case (OP_IADD, OP_ISUB, OP_IMUL, OP_IDIV, OP_IPOW, OP_INEG, OP_IABS, OP_IMOD, OP_IMODULO, OP_IMIN, &
                  OP_IMAX, OP_ISIGN, OP_CVT_I_I, OP_CVT_R_I, OP_NINT, OP_FLOOR, OP_CEILING)
            case default
                return
            end select
        case (BANK_REAL)
            select case (prog%op(n))
            case (OP_RADD, OP_RSUB, OP_RMUL, OP_RDIV, OP_RPOW, OP_RPOWI, OP_RNEG, OP_RABS, OP_RMOD, OP_RMODULO, &
                  OP_RMIN, OP_RMAX, OP_RSIGN, OP_RATAN2, OP_RFUNC, OP_CVT_I_R, OP_CVT_R_R)
            case default
                return
            end select
        case default
            return
        end select
        if (prog%a(n) == t .or. prog%b(n) == t) return
        do i = pc0 + 1, n - 1
            if (prog%d(i) == t .or. prog%a(i) == t .or. prog%b(i) == t .or. prog%c(i) == t) return
        end do
        prog%d(n) = dest
        ok = .true.
    end function retarget

    recursive subroutine gen_assign(s)
        integer, intent(in) :: s
        integer :: id, pc, t, dt, pc0
        type(val_t) :: v
        type(sref_t) :: tr
        logical :: user
        user = user_assign
        user_assign = .false.
        t = nodes(s)%a
        call locate(t)
        if (class_array_dt(t) /= 0) call error('assignment to the whole CLASS array "'//nodes(t)%name// &
                                               '" is not supported yet')
        if (is_any_node(t) .and. .not. raw_any) then
            id = lookup(nodes(t)%name)
            if (.not. syms(id)%is_alloc .and. .not. syms(id)%is_pointer .and. index(syms(id)%name, '%') == 0) &
                call error('CLASS(*) dummy "'//syms(id)%name//'" cannot be assigned to')
            call check_not_intent_in(id)
            call any_store(t, nodes(s)%b)
            return
        end if
        if (nodes(t)%kind == N_CALL .and. nodes(t)%ival <= -2) then
            if (into_object) then
                into_object = .false.
            else
                assign_user = user
                if (assign_polymorphic(t, nodes(s)%b)) then
                    assign_user = .false.
                    return
                end if
                assign_user = .false.
            end if
        end if
        if (is_struct(t, dt)) then
            if (user) then
                if (fin_static(dt)) call finalize_target(t, dt)
            end if
            if (nodes(nodes(s)%b)%kind == N_ARRAY_CONS) then
                call assign_struct_constructor(t, nodes(s)%b, dt)
                return
            end if
            call struct_ref_var(t, tr)
            call assign_struct(tr, nodes(s)%b)
            return
        end if
        if (nodes(t)%kind == N_SUBSTR .or. nodes(t)%kind == N_CALL) then
            if (nodes(t)%kind == N_SUBSTR .or. is_char_scalar(t)) then
                v = gen_expr(nodes(s)%b)
                call locate(t)
                call store_char(t, v)
                return
            end if
        end if
        if (nodes(t)%kind == N_CALL) then
            id = lookup(nodes(t)%name)
            if (id == 0) call error('"'//nodes(t)%name//'" is not an array')
            if (syms(id)%proc > 0) call error('cannot assign to function "'//nodes(t)%name//'"')
            if (syms(id)%rank == 0) call error('"'//nodes(t)%name//'" is not an array')
            if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//syms(id)%name//'"')
            call check_not_intent_in(id)
            if (rank_of(t) == 0) then
                call store_element(t, id, nodes(s)%b)
            else
                call store_section(t, id, nodes(s)%b)
            end if
            return
        end if
        id = variable(nodes(t)%name)
        if (syms(id)%proc > 0) call error('cannot assign to function "'//syms(id)%name//'"')
        if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//syms(id)%name//'"')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('cannot assign to DO variable "'//syms(id)%name//'" inside its loop')
        if (syms(id)%rank > 0) then
            call assign_whole_array(syms(id)%arr, syms(id)%ty, syms(id)%rank, syms(id)%is_alloc, nodes(s)%b, &
                                    syms(id)%name)
            return
        end if
        if (rank_of(nodes(s)%b) > 0) call error('cannot assign an array to the scalar "'//syms(id)%name//'"')
        pc0 = prog%nc
        v = gen_expr(nodes(s)%b)
        call locate(s)
        call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
        v = convert(v, syms(id)%ty)
        ! The operation computing the value can store it in the variable itself.
        if (retarget(pc0, v%slot, syms(id)%slot, bank_of(syms(id)%ty))) return
        select case (bank_of(syms(id)%ty))
        case (BANK_INT); pc = emit(OP_MOVI, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        case (BANK_REAL); pc = emit(OP_MOVR, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        case (BANK_COMPLEX); pc = emit(OP_MOVZ, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        case (BANK_CHAR)
            pc = emit(OP_CSET, syms(id)%slot, v%slot, merge(0, 1, syms(id)%cdeferred), 0, 0, at_line, at_col)
        case default; pc = emit(OP_MOVL, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        end select
    end subroutine gen_assign

    ! ------------------------------------------------------------ derived types
    ! A derived type is flattened into leaves: one per intrinsic-type
    ! component, with nested types expanded (paths such as "q%x"). A variable
    ! p of the type is a set of hidden variables named "p%x", "p%q%x", ...;
    ! an array of the type has one array per leaf, whose first dimensions are
    ! those of the component and whose last are those of the variable. A
    ! component reference such as pts(i)%v(j) is rewritten to an ordinary
    ! reference to the leaf variable, pts%v(j, i), before a statement is
    ! compiled, so all array and scalar machinery applies to components.

    integer function find_type(name) result(dt)
        character(*), intent(in) :: name
        integer :: id
        id = lookup(name)
        dt = 0
        if (id > 0) then
            if (syms(id)%is_type) dt = syms(id)%dt
        end if
        if (dt == 0) call error('"'//name//'" is not a derived type')
    end function find_type

    function dt_name(dt) result(s)
        integer, intent(in) :: dt
        character(:), allocatable :: s
        s = 'type('//dtypes(dt)%name//')'
    end function dt_name

    ! Constant bounds of a shape node into lo and ext; deferred (:) when
    ! allowed. ndef returns the number of deferred dimensions.
    subroutine constant_shape(shape, name, lo, ext, ndef)
        integer, intent(in) :: shape
        character(*), intent(in) :: name
        integer(i8), intent(out) :: lo(MAX_RANK), ext(MAX_RANK)
        integer, intent(out) :: ndef
        integer :: dm, spec
        integer(i8) :: l, h
        lo = 1
        ext = 0
        ndef = 0
        do dm = 1, nkids(shape)
            spec = kid(shape, dm)
            if (nodes(spec)%kind == N_RANGE) then
                if (nodes(spec)%ival /= 0) call error_at(spec, 'array "'//name//'" cannot have an implied shape here')
                if (nodes(spec)%b == 0) then
                    if (nodes(spec)%a /= 0) call error_at(spec, '"'//name//'" cannot have an assumed shape here')
                    ndef = ndef + 1
                    cycle
                end if
                l = const_int(nodes(spec)%a)
                h = const_int(nodes(spec)%b)
            else
                l = 1
                h = const_int(spec)
            end if
            lo(dm) = l
            ext(dm) = max(h - l + 1, 0_i8)
        end do
        call locate(shape)
    end subroutine constant_shape

    subroutine compile_typedef(n)
        integer, intent(in) :: n
        integer :: dt, i, j, k, d, e, attrs, cdt, ty, shape, ndef, clen, sid, slot
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK), len8
        logical :: is_alloc, deferred, is_ptr, owned
        integer :: pdt
        type(val_t) :: fv
        type(dtype_t), allocatable :: tmp(:)
        character(:), allocatable :: cname
        call locate(n)
        if (find_in_scope(cur_scope, nodes(n)%name) > 0) call error('"'//nodes(n)%name//'" is already declared')
        if (.not. allocated(dtypes)) allocate (dtypes(8))
        if (ndtypes == size(dtypes)) then
            allocate (tmp(2*ndtypes))
            tmp(1:ndtypes) = dtypes(1:ndtypes)
            call move_alloc(tmp, dtypes)
        end if
        ndtypes = ndtypes + 1
        dt = ndtypes
        dtypes(dt)%name = nodes(n)%name
        dtypes(dt)%scope = cur_scope
        dtypes(dt)%root = dt
        dtypes(dt)%abstract = nodes(n)%op == 1
        allocate (dtypes(dt)%comps(8), dtypes(dt)%leaves(16))
        if (nodes(n)%a /= 0) then
            ! EXTENDS(parent): the parent component first, then the parent's bindings.
            pdt = find_type(nodes(nodes(n)%a)%name)
            dtypes(dt)%parent = pdt
            dtypes(dt)%root = dtypes(pdt)%root
            lo = 1
            ext = 0
            call add_component(dt, dtypes(pdt)%name, TY_DT, pdt, 0, lo, ext, -1, 0, .false., .false., .false., .false.)
            allocate (dtypes(dt)%binds(max(nkids(n) + dtypes(pdt)%nbind, 1)))
            dtypes(dt)%binds(1:dtypes(pdt)%nbind) = dtypes(pdt)%binds(1:dtypes(pdt)%nbind)
            dtypes(dt)%binds(1:dtypes(pdt)%nbind)%inherited = .true.
            dtypes(dt)%nbind = dtypes(pdt)%nbind
            if (dtypes(pdt)%ntgen > 0) then
                dtypes(dt)%tgens = dtypes(pdt)%tgens(1:dtypes(pdt)%ntgen)
                dtypes(dt)%ntgen = dtypes(pdt)%ntgen
            end if
        else
            allocate (dtypes(dt)%binds(max(nkids(n), 1)))
        end if
        do i = 1, nkids(n)
            d = kid(n, i)
            call locate(d)
            if (nodes(d)%kind == N_BINDING) then
                call add_binding(dt, d)
                cycle
            end if
            attrs = int(nodes(d)%ival)
            is_alloc = iand(attrs, DECL_ALLOCATABLE) /= 0
            is_ptr = iand(attrs, DECL_POINTER) /= 0
            if (iand(attrs, DECL_PARAMETER) /= 0) call error('a component cannot be a PARAMETER')
            if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT + DECL_OPTIONAL) /= 0) &
                call error('INTENT and OPTIONAL are only for dummy arguments')
            if (iand(attrs, DECL_PUBLIC + DECL_PRIVATE) /= 0) call error('PUBLIC and PRIVATE components are not supported yet')
            cdt = 0
            clen = -1
            deferred = .false.
            if (nodes(d)%op == BASE_PROCEDURE) then
                ! A procedure pointer component: the number of its procedure.
                if (.not. is_ptr) call error('a PROCEDURE component must be a POINTER')
                do j = 1, nkids(d)
                    e = kid(d, j)
                    call locate(e)
                    if (nodes(e)%b /= 0 .or. nodes(d)%b /= 0) call error('a procedure pointer cannot be an array')
                    lo = 1
                    ext = 0
                    slot = 0
                    if (nodes(e)%a /= 0) slot = new_slot(BANK_INT, '', .true., ival=0_i8)
                    call add_component(dt, nodes(e)%name, TY_I8, 0, 0, lo, ext, -1, slot, .false., .false., &
                                       .false., .false.)
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%pproc = new_ppc(nodes(d)%name)
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%nopass = iand(attrs, DECL_NOPASS) /= 0
                end do
                cycle
            end if
            if (nodes(d)%op == BASE_DERIVED .and. nodes(d)%name == '*') then
                ! CLASS(*), ALLOCATABLE or POINTER component: its value.
                if (.not. (is_alloc .or. is_ptr)) call error('a CLASS(*) component must be ALLOCATABLE or a POINTER')
                do j = 1, nkids(d)
                    e = kid(d, j)
                    call locate(e)
                    if (nodes(e)%b /= 0 .or. nodes(d)%b /= 0) call error('arrays of CLASS(*) are not supported yet')
                    lo = 1
                    ext = 0
                    call add_component(dt, nodes(e)%name, TY_I8, 0, 0, lo, ext, -1, &
                                       new_slot(BANK_INT, '', .true., ival=0_i8), .false., .false., .false., .false.)
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%is_any = .true.
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%owned = is_alloc
                end do
                cycle
            end if
            owned = .false.
            if (nodes(d)%op == BASE_DERIVED .and. is_alloc .and. nodes(d)%b == 0) then
                owned = .true.
                do j = 1, nkids(d)
                    if (nodes(kid(d, j))%b /= 0) owned = .false.
                end do
            end if
            if (nodes(d)%op == BASE_DERIVED .and. (is_ptr .or. owned)) then
                ! A pointer to a derived type (this one, for a linked list): its
                ! handle, an INTEGER.
                if (nodes(d)%name == nodes(n)%name) then
                    pdt = dt
                else
                    pdt = find_type(nodes(d)%name)
                end if
                do j = 1, nkids(d)
                    e = kid(d, j)
                    call locate(e)
                    cname = nodes(e)%name
                    if (nodes(e)%b /= 0 .or. nodes(d)%b /= 0) &
                        call error('arrays of pointers to derived types are not supported yet')
                    if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) &
                        call error('a pointer component is initialized with "=> null()"')
                    slot = 0
                    if (nodes(e)%a /= 0 .or. owned) slot = new_slot(BANK_INT, '', .true., ival=0_i8)
                    lo = 1
                    ext = 0
                    call add_component(dt, cname, TY_I8, 0, 0, lo, ext, -1, slot, .false., .false., .false., .false.)
                    dtypes(dt)%comps(dtypes(dt)%ncomp)%ptr_dt = pdt
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%ptr_dt = pdt
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%is_class = iand(attrs, DECL_CLASS) /= 0
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%owned = owned
                    if (owned .and. dtypes(pdt)%heap == 0 .and. pdt /= dt) &
                        call error(dt_name(pdt)//' cannot be an ALLOCATABLE component yet, since it has '// &
                                   'ALLOCATABLE or POINTER components')
                end do
                cycle
            end if
            if (nodes(d)%op == BASE_DERIVED) then
                if (nodes(d)%name == nodes(n)%name) &
                    call error('a type cannot contain a component of its own type, except a pointer')
                cdt = find_type(nodes(d)%name)
                if (cdt == dt) call error('a type cannot contain a component of its own type')
                if (is_alloc) call error('ALLOCATABLE components of derived type are not supported yet')
                ty = TY_DT
            else
                ty = base_type(nodes(d)%op, nodes(d)%a)
                if (ty == TY_STR .and. iand(attrs, DECL_LEN_COLON) /= 0) then
                    if (.not. is_alloc) call error('a CHARACTER component of deferred length (len=:) must be ALLOCATABLE')
                    deferred = .true.
                else if (ty == TY_STR) then
                    if (iand(attrs, DECL_LEN_STAR + DECL_LEN_COLON) /= 0) &
                        call error('a CHARACTER component must have a constant length')
                    clen = 1
                    if (nodes(d)%c /= 0) then
                        len8 = const_int(nodes(d)%c)
                        clen = int(max(len8, 0_i8))
                    end if
                end if
            end if
            do j = 1, nkids(d)
                e = kid(d, j)
                call locate(e)
                cname = nodes(e)%name
                do k = 1, dtypes(dt)%ncomp
                    if (dtypes(dt)%comps(k)%name == cname) call error('component "'//cname//'" is declared twice')
                end do
                if (dtypes(dt)%parent /= 0) then
                    if (component_path_len(dtypes(dt)%parent, cname) > 0) &
                        call error('component "'//cname//'" is already a component of the parent type')
                end if
                shape = nodes(e)%b
                if (shape == 0) shape = nodes(d)%b
                lo = 1
                ext = 0
                ndef = 0
                if (is_ptr) then
                    if (shape /= 0) then
                        if (.not. is_assumed_shape(shape)) &
                            call error('POINTER component "'//cname//'" must have a deferred shape, such as (:)')
                    end if
                    if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) &
                        call error('a pointer component is initialized with "=> null()"')
                    call add_component(dt, cname, ty, cdt, max(nkids_or_zero(shape), 1), lo, ext, clen, 0, &
                                       .false., .false., .true., shape == 0)
                    cycle
                end if
                if (shape /= 0) then
                    call constant_shape(shape, cname, lo, ext, ndef)
                    if (is_alloc .and. ndef /= nkids(shape)) &
                        call error('ALLOCATABLE component "'//cname//'" must have a deferred shape, such as (:)')
                    if (.not. is_alloc .and. ndef > 0) call error('component "'//cname//'" needs constant bounds')
                    if (deferred) call error('arrays of deferred-length CHARACTER components are not supported yet')
                else if (is_alloc .and. .not. deferred) then
                    call error('ALLOCATABLE scalar components are not supported yet; "'//cname// &
                               '" needs a shape such as (:)')
                end if
                slot = 0
                if (nodes(e)%a /= 0) then
                    if (is_alloc) call error('an ALLOCATABLE component cannot have a default value')
                    if (cdt /= 0) call error('a default value for a derived-type component is not supported yet')
                    if (rank_of(nodes(e)%a) > 0) call error('the default value of a component must be a scalar')
                    slot = const_value(nodes(e)%a, ty, cname)
                    if (ty == TY_STR) prog%cinit(slot)%s = fit_text(prog%cinit(slot)%s, clen)
                end if
                call add_component(dt, cname, ty, cdt, nkids_or_zero(shape), lo, ext, clen, slot, &
                                   is_alloc .and. .not. deferred, deferred, .false., .false.)
            end do
        end do
        call locate(n)
        if (dtypes(dt)%nleaf == 0 .and. .not. dtypes(dt)%abstract) call error('a type must have at least one component')
        if (dtypes(dt)%nleaf == 0) then
            ! (With a default value, so that constructors need not give it.)
            fv = logical_const(.false.)
            call add_component(dt, '$empty', TY_L, 0, 0, lo, ext, -1, fv%slot, .false., .false., .false., .false.)
        end if
        sid = add_symbol(nodes(n)%name, TY_NONE, 0, .false.)
        syms(sid)%is_type = .true.
        syms(sid)%dt = dt
        call make_heap(dt)
        if (nodes(n)%ival == 1) syms(sid)%access = 2
        if (nodes(n)%ival == 2) syms(sid)%access = 1
    contains
        integer function nkids_or_zero(sh)
            integer, intent(in) :: sh
            nkids_or_zero = 0
            if (sh /= 0) nkids_or_zero = nkids(sh)
        end function nkids_or_zero
    end subroutine compile_typedef

    ! The heap for objects of type dt that are allocated through pointers: a
    ! hidden array of the type, which grows (unless its components cannot be
    ! in an array of structures: then pointers to the type are not supported).
    subroutine make_heap(dt)
        integer, intent(in) :: dt
        integer :: m, sh, rg, root, arr, id, lid, pid, plid
        logical :: saved_static
        character(:), allocatable :: pname
        do m = 1, dtypes(dt)%nleaf
            if (dtypes(dt)%leaves(m)%alloc .or. dtypes(dt)%leaves(m)%pointer) return
        end do
        sh = new_node(N_SHAPE, at_line, at_col)
        rg = new_node(N_RANGE, at_line, at_col)
        call add_kid(sh, rg)
        if (dtypes(dt)%parent /= 0) then
            if (dtypes(dtypes(dt)%parent)%heap == 0) return
        end if
        saved_static = static_decl
        static_decl = .true.
        call declare_dt_var('$heap#'//int_str(int(dt, i8)), dt, sh, .true.)
        static_decl = saved_static
        dtypes(dt)%heap = lookup('$heap#'//int_str(int(dt, i8)))
        root = dtypes(dt)%root
        if (dt == root) then
            dtypes(dt)%heap_count = new_slot(BANK_INT, '', .true., ival=0_i8)
            ! The dynamic type of each object.
            arr = new_array('$tid#'//int_str(int(dt, i8)), 1)
            call set_array_type(arr, TY_I8)
            prog%arrays(arr)%is_allocatable = .true.
            id = add_symbol('$tid#'//int_str(int(dt, i8)), TY_I8, 0, .false.)
            syms(id)%rank = 1
            syms(id)%arr = arr
            dtypes(dt)%tid_arr = id
            allocate (dtypes(dt)%cols(16))
            call add_col(arr)
        else
            dtypes(dt)%heap_count = dtypes(root)%heap_count
        end if
        ! Inherited leaves share the parent's arrays; the others are new
        ! columns of the hierarchy.
        pname = ''
        if (dtypes(dt)%parent /= 0) pname = dtypes(dt)%comps(1)%name//'%'
        do m = 1, dtypes(dt)%nleaf
            lid = find_in_scope(cur_scope, '$heap#'//int_str(int(dt, i8))//'%'//dtypes(dt)%leaves(m)%path)
            if (len(pname) > 0) then
                if (index(dtypes(dt)%leaves(m)%path, pname) == 1) then
                    pid = dtypes(dtypes(dt)%parent)%heap
                    plid = find_in_scope(syms(pid)%scope, syms(pid)%name//'%'// &
                                         dtypes(dt)%leaves(m)%path(len(pname) + 1:))
                    syms(lid)%arr = syms(plid)%arr
                    cycle
                end if
            end if
            call add_col(syms(lid)%arr)
        end do
    contains
        subroutine add_col(a)
            integer, intent(in) :: a
            integer, allocatable :: tmp(:)
            if (dtypes(root)%ncols == size(dtypes(root)%cols)) then
                allocate (tmp(2*dtypes(root)%ncols))
                tmp(1:dtypes(root)%ncols) = dtypes(root)%cols(1:dtypes(root)%ncols)
                call move_alloc(tmp, dtypes(root)%cols)
            end if
            dtypes(root)%ncols = dtypes(root)%ncols + 1
            dtypes(root)%cols(dtypes(root)%ncols) = a
        end subroutine add_col
    end subroutine make_heap

    ! Types with one component v of each intrinsic type, whose objects hold
    ! intrinsic values in CLASS(*).
    subroutine make_wrappers()
        integer :: ty, dt
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK)
        type(dtype_t), allocatable :: tmp(:)
        lo = 1
        ext = 0
        do ty = TY_I4, TY_C8
            if (ty == TY_DT) cycle
            if (.not. allocated(dtypes)) allocate (dtypes(16))
            if (ndtypes == size(dtypes)) then
                allocate (tmp(2*ndtypes))
                tmp(1:ndtypes) = dtypes(1:ndtypes)
                call move_alloc(tmp, dtypes)
            end if
            ndtypes = ndtypes + 1
            dt = ndtypes
            dtypes(dt)%name = lower(type_name(ty))
            dtypes(dt)%scope = cur_scope
            dtypes(dt)%root = dt
            allocate (dtypes(dt)%comps(2), dtypes(dt)%leaves(2), dtypes(dt)%binds(1))
            call add_component(dt, 'v', ty, 0, 0, lo, ext, -1, 0, .false., ty == TY_STR, .false., .false.)
            call make_heap(dt)
            wrapper(ty) = dt
        end do
    end subroutine make_wrappers

    ! Whether n designates a CLASS(*) entity (variable, dummy or component).
    logical function is_any_node(n) result(yes)
        integer, intent(in) :: n
        integer :: id
        yes = .false.
        if (nodes(n)%kind /= N_NAME .and. nodes(n)%kind /= N_CALL) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        yes = syms(id)%is_any
    end function is_any_node

    ! The component v of the wrapper object (type w) with handle node h.
    function wrapper_value(w, h) result(e)
        integer, intent(in) :: w, h
        integer :: e
        e = new_node(N_CALL, nodes(h)%line, nodes(h)%col)
        nodes(e)%name = heap_name(w)//'%v'
        call add_kid(e, h)
    end function wrapper_value

    ! Symbol hsym gets type t * ANY_SHIFT + the object in symbol row.
    subroutine any_combine(hsym, t, row)
        integer, intent(in) :: hsym, row
        type(val_t), intent(in) :: t
        type(val_t) :: sh, m
        integer :: pc
        sh = constant_int(ANY_SHIFT, TY_I8)
        m = temp(TY_I8)
        pc = emit(OP_IMUL, m%slot, t%slot, sh%slot, 0, 8, at_line, at_col)
        pc = emit(OP_IADD, syms(hsym)%slot, m%slot, syms(row)%slot, 0, 8, at_line, at_col)
    end subroutine any_combine

    ! A new CLASS(*) value holding a copy of e, in a new hidden variable
    ! (returned); row gets the object's handle (0 for a copy of a CLASS(*)),
    ! w its type when that is known (0 otherwise).
    recursive integer function any_value(e, row, w) result(hid)
        integer, intent(in) :: e
        integer, intent(out) :: row, w
        integer :: hv, edt, pc, t
        logical :: poly
        type(val_t) :: v, tv
        hid = hidden_handle()
        row = 0
        w = 0
        if (is_any_node(e)) then
            v = gen_expr(e)
            call locate(e)
            pc = emit(OP_ANY_CLONE, syms(hid)%slot, v%slot, 0, 0, 0, at_line, at_col)
            return
        end if
        row = hidden_handle()
        hv = dt_handle(e, edt, poly)
        if (hv /= 0) then
            call clone_object(row, hv, edt)
            if (poly) then
                t = new_node(N_CALL, at_line, at_col)
                nodes(t)%name = tid_name(edt)
                call add_kid(t, name_node_of(row))
                tv = gen_expr(t)
            else
                tv = constant_int(int(edt, i8), TY_I8)
                w = edt
            end if
        else if (is_struct(e, edt)) then
            if (dtypes(edt)%heap == 0) call error_at(e, dt_name(edt)//' cannot be held by CLASS(*) yet, since it '// &
                                                    'has ALLOCATABLE or POINTER components')
            call new_object(row, edt)
            call emit_assignment(heap_element(edt, name_node_of(row)), e)
            tv = constant_int(int(edt, i8), TY_I8)
            w = edt
        else
            if (rank_of(e) > 0) call error_at(e, 'arrays in CLASS(*) are not supported yet')
            t = value_type(e)
            call locate(e)
            if (t == TY_NONE .or. t > TY_C8) call error_at(e, 'this value cannot be held by CLASS(*)')
            w = wrapper(t)
            call new_object(row, w)
            call emit_assignment(wrapper_value(w, name_node_of(row)), e)
            tv = constant_int(int(w, i8), TY_I8)
        end if
        call any_combine(hid, tv, row)
    end function any_value

    ! t = e for a CLASS(*) entity t: a copy of e (the old object is freed).
    recursive subroutine any_store(t, e)
        integer, intent(in) :: t, e
        integer :: hid, row, w, pc
        type(val_t) :: old
        hid = any_value(e, row, w)
        old = gen_expr(t)
        call locate(t)
        pc = emit(OP_ANY_FREE, 0, old%slot, 0, 0, 0, at_line, at_col)
        call raw_store(t, name_node_of(hid))
    end subroutine any_store

    ! t = v, storing the value v itself in CLASS(*) t.
    recursive subroutine raw_store(t, v)
        integer, intent(in) :: t, v
        logical :: keep
        keep = raw_any
        raw_any = .true.
        call emit_assignment(t, v)
        raw_any = keep
    end subroutine raw_store

    ! The dynamic-type array of the hierarchy of dt, visible in the current scope.
    function tid_name(dt) result(nm)
        integer, intent(in) :: dt
        character(:), allocatable :: nm
        integer :: hid, aid, sc
        hid = dtypes(dtypes(dt)%root)%tid_arr
        nm = syms(hid)%name
        if (lookup(nm) /= 0) return
        aid = add_symbol(nm, TY_I8, 0, .false.)
        sc = syms(aid)%scope
        syms(aid) = syms(hid)
        syms(aid)%scope = sc
        syms(aid)%access = 0
    end function tid_name

    ! Whether type t is type base or an extension of it.
    logical function extends_type(t, base) result(yes)
        integer, intent(in) :: t, base
        integer :: u
        yes = .false.
        u = t
        do while (u /= 0)
            if (u == base) then
                yes = .true.
                return
            end if
            u = dtypes(u)%parent
        end do
    end function extends_type

    ! A new object of type dt: its handle goes to the variable of symbol hsym.
    recursive subroutine new_object(hsym, dt)
        integer, intent(in) :: hsym, dt
        integer :: pc, c, root, t, z
        character(:), allocatable :: hn
        hn = heap_name(dt)
        root = dtypes(dt)%root
        pc = emit(OP_HALLOC, syms(hsym)%slot, root, dtypes(dt)%heap_count, 0, 0, at_line, at_col)
        do c = 1, dtypes(root)%ncols
            pc = emit(OP_HEAP_GROW, 0, dtypes(root)%cols(c), dtypes(dt)%heap_count, 0, 0, at_line, at_col)
        end do
        t = new_node(N_CALL, at_line, at_col)
        nodes(t)%name = tid_name(dt)
        z = new_node(N_NAME, at_line, at_col)
        nodes(z)%name = syms(hsym)%name
        call add_kid(t, z)
        z = new_node(N_INT, at_line, at_col)
        nodes(z)%name = int_str(int(dt, i8))
        nodes(z)%ival = dt
        call emit_assignment(t, z)
    end subroutine new_object

    ! A copy of the object with handle node src (of hierarchy dt), whatever its
    ! dynamic type: the handle of the new object is in symbol hsym.
    recursive subroutine clone_object(hsym, src, dt)
        integer, intent(in) :: hsym, src, dt
        integer :: pc, c, root
        type(val_t) :: sv
        root = dtypes(dt)%root
        sv = gen_expr(src)
        call locate(src)
        pc = emit(OP_HALLOC, syms(hsym)%slot, root, dtypes(dt)%heap_count, 0, 0, at_line, at_col)
        do c = 1, dtypes(root)%ncols
            pc = emit(OP_HEAP_GROW, 0, dtypes(root)%cols(c), dtypes(dt)%heap_count, 0, 0, at_line, at_col)
        end do
        pc = emit(OP_HROW_COPY, 0, root, syms(hsym)%slot, sv%slot, 0, at_line, at_col)
    end subroutine clone_object

    ! An ALLOCATABLE component (handle t) takes a copy of the object of handle
    ! v, or none when v is 0; its old object is freed.
    recursive subroutine copy_owned(t, v, dt)
        integer, intent(in) :: t, v, dt
        integer :: hid, pc, j
        type(val_t) :: sv, old, z, c
        hid = hidden_handle()
        z = constant_int(0_i8, TY_I8)
        pc = emit(OP_MOVI, syms(hid)%slot, z%slot, 0, 0, 0, at_line, at_col)
        sv = gen_expr(v)
        call locate(v)
        c = temp(TY_L)
        pc = emit(OP_INE, c%slot, sv%slot, z%slot, 0, 0, at_line, at_col)
        j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        call clone_object(hid, v, dt)
        call patch_target(j, prog%nc + 1)
        old = gen_expr(t)
        call locate(t)
        pc = emit(OP_HFREE, 0, dtypes(dt)%root, old%slot, 0, 0, at_line, at_col)
        call emit_assignment(t, name_node_of(hid))
    end subroutine copy_owned

    ! A hidden INTEGER(8) variable, for a handle.
    integer function hidden_handle() result(hid)
        nhidden = nhidden + 1
        hid = add_symbol('$k'//int_str(int(nhidden, i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
    end function hidden_handle

    function name_node_of(hid) result(e)
        integer, intent(in) :: hid
        integer :: e
        e = new_node(N_NAME, at_line, at_col)
        nodes(e)%name = syms(hid)%name
    end function name_node_of

    ! The heap of dt, visible in the current scope under its hidden name.
    function heap_name(dt) result(nm)
        integer, intent(in) :: dt
        character(:), allocatable :: nm
        if (dtypes(dt)%heap == 0) call error('pointers to '//dt_name(dt)//' are not supported yet, since it has '// &
                                             'ALLOCATABLE or POINTER components')
        nm = '$heap#'//int_str(int(dt, i8))
        if (lookup(nm) == 0) call alias_heap(dt)
    end function heap_name

    ! The heap of dt and its leaves, under their own names, in the current scope.
    subroutine alias_heap(dt)
        integer, intent(in) :: dt
        integer :: hid, m, lid, aid, sc
        hid = dtypes(dt)%heap
        call copy_sym(hid)
        do m = 1, dtypes(dt)%nleaf
            lid = find_in_scope(syms(hid)%scope, syms(hid)%name//'%'//dtypes(dt)%leaves(m)%path)
            if (lid > 0) call copy_sym(lid)
        end do
    contains
        subroutine copy_sym(id)
            integer, intent(in) :: id
            aid = add_symbol(syms(id)%name, syms(id)%ty, 0, .false.)
            sc = syms(aid)%scope
            syms(aid) = syms(id)
            syms(aid)%scope = sc
            syms(aid)%access = 0
        end subroutine copy_sym
    end subroutine alias_heap

    ! The object designated by pointer handle node h: the heap element.
    integer function heap_element(dt, h, poly) result(e)
        integer, intent(in) :: dt, h
        logical, intent(in), optional :: poly
        e = new_node(N_CALL, nodes(h)%line, nodes(h)%col)
        nodes(e)%name = heap_name(dt)
        nodes(e)%ival = -2
        ! -3 marks a polymorphic object, whose type-bound calls are dispatched.
        if (present(poly)) then
            if (poly) nodes(e)%ival = -3
        end if
        call add_kid(e, h)
    end function heap_element

    ! If n designates a pointer to a derived type (the pointer, a handle leaf
    ! or a dereferenced pointer), the node of its handle; else 0. dt is its type.
    recursive integer function dt_handle(n, dt, poly) result(h)
        integer, intent(in) :: n
        integer, intent(out) :: dt
        logical, intent(out), optional :: poly
        integer :: id, i, k
        h = 0
        dt = 0
        if (present(poly)) poly = .false.
        if (nodes(n)%kind == N_CALL .and. nodes(n)%ival <= -2) then
            h = kid(n, 1)
            id = lookup(nodes(n)%name)
            dt = syms(id)%dt
            if (present(poly)) poly = nodes(n)%ival == -3
            return
        end if
        if (nodes(n)%kind /= N_NAME .and. nodes(n)%kind /= N_CALL) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (syms(id)%ptr_dt == 0) return
        if (syms(id)%rank > 0) then
            ! An array of handles (a CLASS array): only an element is a handle.
            if (nodes(n)%kind /= N_CALL) return
            if (nkids(n) /= syms(id)%rank) return
            do i = 1, nkids(n)
                k = kid(n, i)
                if (nodes(k)%kind == N_RANGE .or. nodes(k)%kind == N_KWARG) return
                if (rank_of(k) > 0) return
            end do
        end if
        dt = syms(id)%ptr_dt
        if (present(poly)) poly = syms(id)%is_class
        if (syms(id)%ty == TY_DT) then
            h = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(h)%name = syms(id)%name//'$h'
        else
            h = n
        end if
    end function dt_handle

    ! A pointer to a derived type used as a structure becomes its object.
    recursive integer function dt_deref(n) result(r)
        integer, intent(in) :: n
        integer :: h, dt
        logical :: poly
        r = n
        if (nodes(n)%kind == N_CALL .and. nodes(n)%ival <= -2) return
        h = dt_handle(n, dt, poly)
        if (h /= 0) r = heap_element(dt, h, poly)
    end function dt_deref

    ! ------------------------------------------------------------ finalization
    ! Whether an object of (dynamic) type dt needs finalization: FINAL
    ! subroutines of its own, or of its parent or components.
    recursive logical function fin_static(dt) result(yes)
        integer, intent(in) :: dt
        integer :: c, c0, lf
        yes = .false.
        if (nfinals_total == 0 .or. dt <= 0) return
        select case (dtypes(dt)%fin_state)
        case (1, 3)
            return
        case (2)
            yes = .true.
            return
        end select
        dtypes(dt)%fin_state = 1
        if (allocated(dtypes(dt)%finals)) yes = size(dtypes(dt)%finals) > 0
        if (.not. yes .and. dtypes(dt)%parent /= 0) yes = fin_static(dtypes(dt)%parent)
        c0 = 1
        if (dtypes(dt)%parent /= 0) c0 = 2
        do c = c0, dtypes(dt)%ncomp
            if (yes) exit
            if (dtypes(dt)%comps(c)%dt /= 0) then
                yes = fin_static(dtypes(dt)%comps(c)%dt)
            else if (dtypes(dt)%comps(c)%ptr_dt /= 0) then
                lf = dtypes(dt)%comps(c)%leaf0
                if (dtypes(dt)%leaves(lf)%owned) yes = needs_final(dtypes(dt)%comps(c)%ptr_dt, &
                                                                   dtypes(dt)%leaves(lf)%is_class)
            end if
        end do
        dtypes(dt)%fin_state = merge(2, 3, yes)
    end function fin_static

    ! Whether an object of declared type dt (polymorphic or not) needs it.
    recursive logical function needs_final(dt, poly) result(yes)
        integer, intent(in) :: dt
        logical, intent(in) :: poly
        integer :: t
        yes = .false.
        if (nfinals_total == 0) return
        if (.not. poly) then
            yes = fin_static(dt)
            return
        end if
        do t = 1, ndtypes
            if (extends_type(t, dt)) then
                if (fin_static(t)) yes = .true.
            end if
        end do
    end function needs_final

    ! The FINAL subroutine of dt for objects of rank r (elemental ones too,
    ! if elem), or 0; each is checked when first used.
    integer function final_proc(dt, r, elem) result(pid)
        integer, intent(in) :: dt, r
        logical, intent(in) :: elem
        integer :: k, p, e
        pid = 0
        e = 0
        if (.not. allocated(dtypes(dt)%finals)) return
        do k = 1, size(dtypes(dt)%finals)
            p = checked_final(dt, k)
            if (procs(p)%elemental) then
                e = p
            else if (procs(p)%orank(1) == r) then
                pid = p
            end if
        end do
        if (pid == 0 .and. elem) pid = e
    end function final_proc

    integer function checked_final(dt, k) result(pid)
        integer, intent(in) :: dt, k
        integer :: id, i
        character(:), allocatable :: nm
        nm = dtypes(dt)%finals(k)%s
        pid = 0
        id = find_in_scope(dtypes(dt)%scope, nm)
        if (id > 0) pid = syms(id)%proc
        if (pid == 0) call error_at(dtypes(dt)%fin_node, 'final subroutine "'//nm//'" of '//dt_name(dt)// &
                                    ' must be a module procedure')
        if (.not. procs(pid)%is_sub) call error_at(dtypes(dt)%fin_node, 'final subroutine "'//nm//'" must be a '// &
                                                   'subroutine')
        if (procs(pid)%ono /= 1) call error_at(dtypes(dt)%fin_node, 'final subroutine "'//nm//'" must have '// &
                                               'exactly one argument')
        if (procs(pid)%oclass(1)) call error_at(dtypes(dt)%fin_node, 'the argument of final subroutine "'//nm// &
                                                '" cannot be polymorphic')
        if (procs(pid)%odt(1) /= dt) call error_at(dtypes(dt)%fin_node, 'the argument of final subroutine "'// &
                                                   nm//'" must be of '//dt_name(dt))
        do i = 1, size(dtypes(dt)%finals)
            if (i /= k .and. dtypes(dt)%finals(i)%s == nm) &
                call error_at(dtypes(dt)%fin_node, 'final subroutine "'//nm//'" is given twice')
        end do
    end function checked_final

    ! Every FINAL subroutine is checked, whether used or not.
    subroutine check_finals()
        integer :: dt, k, pid
        if (nfinals_total == 0) return
        do dt = 1, ndtypes
            if (.not. allocated(dtypes(dt)%finals)) cycle
            do k = 1, size(dtypes(dt)%finals)
                pid = checked_final(dt, k)
            end do
        end do
    end subroutine check_finals

    ! CALL final subroutine pid (object n).
    recursive subroutine call_final(pid, n)
        integer, intent(in) :: pid, n
        integer :: s
        s = new_node(N_CALL_STMT, at_line, at_col)
        nodes(s)%name = proc_alias(pid)
        call add_kid(s, n)
        call gen_stmt(s)
    end subroutine call_final

    function comp_node(n, name) result(c)
        integer, intent(in) :: n
        character(*), intent(in) :: name
        integer :: c
        c = new_node(N_COMPONENT, at_line, at_col)
        nodes(c)%name = name
        nodes(c)%a = n
    end function comp_node

    ! Finalization of structure n (a scalar) of type dt: its FINAL subroutine
    ! (mode 0; mode 1: only an elemental one; mode 2: none), its components
    ! and then its parent.
    recursive subroutine finalize_obj(n, dt, mode)
        integer, intent(in) :: n, dt, mode
        integer :: pid, c, c0, lf, cn, hn
        logical :: keep
        if (.not. fin_static(dt)) return
        fin_depth = fin_depth + 1
        if (fin_depth > 200) call error('finalization is nested too deeply')
        dtypes(dt)%fin_busy = dtypes(dt)%fin_busy + 1
        pid = 0
        if (mode == 0) pid = final_proc(dt, 0, .true.)
        if (mode == 1) then
            pid = final_proc(dt, -1, .true.)
            if (pid > 0) then
                if (.not. procs(pid)%elemental) pid = 0
            end if
        end if
        if (pid > 0) call call_final(pid, n)
        c0 = 1
        if (dtypes(dt)%parent /= 0) c0 = 2
        do c = c0, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(c)%dt /= 0) then
                if (.not. fin_static(dtypes(dt)%comps(c)%dt)) cycle
                cn = comp_node(n, dtypes(dt)%comps(c)%name)
                if (dtypes(dt)%comps(c)%rank == 0) then
                    call finalize_obj(cn, dtypes(dt)%comps(c)%dt, 0)
                else
                    call finalize_arr(cn, dtypes(dt)%comps(c)%dt)
                end if
            else if (dtypes(dt)%comps(c)%ptr_dt /= 0) then
                lf = dtypes(dt)%comps(c)%leaf0
                if (.not. dtypes(dt)%leaves(lf)%owned .or. dtypes(dt)%leaves(lf)%is_any) cycle
                if (.not. needs_final(dtypes(dt)%comps(c)%ptr_dt, dtypes(dt)%leaves(lf)%is_class)) cycle
                ! An ALLOCATABLE component: its handle.
                cn = comp_node(n, dtypes(dt)%comps(c)%name)
                keep = keep_pointers
                keep_pointers = .true.
                call canon_tree(cn)
                hn = canon_leaf(cn)
                keep_pointers = keep
                call finalize_handle(hn, dtypes(dt)%comps(c)%ptr_dt, dtypes(dt)%leaves(lf)%is_class)
            end if
        end do
        if (dtypes(dt)%parent /= 0) then
            if (fin_static(dtypes(dt)%parent)) &
                call finalize_obj(comp_node(n, dtypes(dt)%comps(1)%name), dtypes(dt)%parent, mode)
        end if
        dtypes(dt)%fin_busy = dtypes(dt)%fin_busy - 1
        fin_depth = fin_depth - 1
    end subroutine finalize_obj

    ! Finalization of the object of type t with handle h: inline, or (in the
    ! finalization of an object of type t) by a call of the out-of-line one.
    recursive subroutine finalize_row(h, t)
        integer, intent(in) :: h, t
        integer :: pc
        type(val_t) :: v
        if (dtypes(t)%fin_busy == 0) then
            call finalize_obj(heap_element(t, h), t, 0)
            return
        end if
        if (dtypes(t)%fin_entry == 0) call make_finalizer(t)
        v = gen_expr(h)
        call locate(h)
        pc = emit(OP_MOVI, dtypes(t)%fin_g, v%slot, 0, 0, 0, at_line, at_col)
        pc = emit(OP_CALL, 0, dtypes(t)%fin_entry, 0, 0, 0, at_line, at_col)
    end subroutine finalize_row

    ! The out-of-line finalization of an object of type t (jumped over
    ! here): the handle in slot fin_g is pushed on a stack of its own, so
    ! that it can call itself.
    recursive subroutine make_finalizer(t)
        integer, intent(in) :: t
        integer :: j, pc, e, shape, r, sid, spid, gid
        character(:), allocatable :: sname
        logical :: keep
        type(val_t) :: one
        nhidden = nhidden + 1
        sname = '$fs'//int_str(int(nhidden, i8))
        e = new_node(N_ENTITY, at_line, at_col)
        nodes(e)%name = sname
        shape = new_node(N_SHAPE, at_line, at_col)
        r = new_node(N_RANGE, at_line, at_col)
        call add_kid(shape, r)
        keep = static_decl
        static_decl = .true.
        call declare_array(e, sname, TY_I8, shape, .false., .true.)
        static_decl = keep
        sid = lookup(sname)
        spid = add_symbol(sname//'$sp', TY_I8, new_slot(BANK_INT, '', .true., ival=0_i8), .false.)
        gid = add_symbol(sname//'$g', TY_I8, new_slot(BANK_INT, '', .true., ival=0_i8), .false.)
        dtypes(t)%fin_g = syms(gid)%slot
        j = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        dtypes(t)%fin_entry = prog%nc + 1
        one = constant_int(1_i8, TY_I8)
        pc = emit(OP_IADD, syms(spid)%slot, syms(spid)%slot, one%slot, 0, 8, at_line, at_col)
        pc = emit(OP_HEAP_GROW, 0, syms(sid)%arr, syms(spid)%slot, 0, 0, at_line, at_col)
        call emit_assignment(element_of(sname, spid), name_node_of(gid))
        call finalize_obj(heap_element(t, element_of(sname, spid)), t, 0)
        pc = emit(OP_ISUB, syms(spid)%slot, syms(spid)%slot, one%slot, 0, 8, at_line, at_col)
        pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
        call patch_target(j, prog%nc + 1)
    end subroutine make_finalizer

    ! Finalization of array of structures n (type dt): the FINAL subroutine
    ! of its rank, else an elemental one for each element; and the
    ! components and parents of each element.
    recursive subroutine finalize_arr(n, dt)
        integer, intent(in) :: n, dt
        integer :: r, pid, pe, iv, top, jexit, c, c0
        logical :: more
        r = rank_of(n)
        pid = final_proc(dt, r, .false.)
        if (pid > 0) call call_final(pid, n)
        pe = 0
        if (pid == 0) then
            pe = final_proc(dt, -1, .true.)
            if (pe > 0) then
                if (.not. procs(pe)%elemental) pe = 0
            end if
        end if
        more = .false.
        if (dtypes(dt)%parent /= 0) more = fin_static(dtypes(dt)%parent)
        c0 = 1
        if (dtypes(dt)%parent /= 0) c0 = 2
        do c = c0, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(c)%dt /= 0) then
                if (fin_static(dtypes(dt)%comps(c)%dt)) more = .true.
            else if (dtypes(dt)%comps(c)%ptr_dt /= 0) then
                if (dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%owned) more = .true.
            end if
        end do
        if (pe == 0 .and. .not. more) return
        if (nodes(n)%kind /= N_NAME .or. r /= 1) &
            call error_at(n, 'finalization of this array is not supported yet (only of whole arrays of rank 1)')
        call loop_begin(nodes(n)%name, iv, top, jexit)
        call finalize_obj(element_of(nodes(n)%name, iv), dt, merge(1, 2, pid == 0))
        call loop_end(iv, top, jexit)
    end subroutine finalize_arr

    ! Finalization of the object with handle h (none when h is 0), by its
    ! dynamic type if poly.
    recursive subroutine finalize_handle(h, dt, poly, mode)
        integer, intent(in) :: h, dt
        logical, intent(in) :: poly
        integer, intent(in), optional :: mode
        integer :: pc, j, t, tn, jt, md
        type(val_t) :: hv, z, c, tv, tc
        md = 0
        if (present(mode)) md = mode
        hv = gen_expr(h)
        call locate(h)
        z = constant_int(0_i8, TY_I8)
        c = temp(TY_L)
        pc = emit(OP_INE, c%slot, hv%slot, z%slot, 0, 0, at_line, at_col)
        j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        if (md /= 0) then
            ! An element of a CLASS array: no FINAL subroutine of rank 1 yet.
            do t = 1, ndtypes
                if (.not. extends_type(t, dt)) cycle
                if (.not. fin_static(t)) cycle
                if (final_proc(t, 1, .false.) /= 0) &
                    call error('finalization of CLASS arrays by FINAL subroutines of rank 1 is not supported yet')
            end do
        end if
        if (md /= 0 .and. .not. poly) then
            call finalize_obj(heap_element(dt, h), dt, md)
        else if (.not. poly) then
            call finalize_row(h, dt)
        else
            tn = new_node(N_CALL, at_line, at_col)
            nodes(tn)%name = tid_name(dt)
            call add_kid(tn, h)
            tv = gen_expr(tn)
            do t = 1, ndtypes
                if (.not. extends_type(t, dt)) cycle
                if (.not. fin_static(t)) cycle
                tc = constant_int(int(t, i8), TY_I8)
                c = temp(TY_L)
                pc = emit(OP_IEQ, c%slot, tv%slot, tc%slot, 0, 0, at_line, at_col)
                jt = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
                if (md /= 0) then
                    call finalize_obj(heap_element(t, h), t, md)
                else
                    call finalize_row(h, t)
                end if
                call patch_target(jt, prog%nc + 1)
            end do
        end if
        call patch_target(j, prog%nc + 1)
    end subroutine finalize_handle

    ! Finalization of variable name (a structure, an array of them, an
    ! ALLOCATABLE or CLASS one, or a CLASS array), if allocated.
    recursive subroutine finalize_entity(name)
        character(*), intent(in) :: name
        integer :: id, iv, top, jexit, pc, j, c
        type(val_t) :: v
        id = lookup(name)
        if (id == 0) return
        if (syms(id)%ptr_dt > 0 .and. syms(id)%rank == 0) then
            call finalize_handle(name_node_of(lookup(name//'$h')), syms(id)%ptr_dt, syms(id)%is_class)
        else if (syms(id)%ptr_dt > 0) then
            if (.not. is_class_array(id)) return
            v = gen_expr(alloc_call(name//'$h'))
            j = emit(OP_JMPF, 0, v%slot, 0, 0, 0, at_line, at_col)
            call loop_begin(name//'$h', iv, top, jexit)
            call finalize_handle(element_of(name//'$h', iv), syms(id)%ptr_dt, .true., 1)
            call loop_end(iv, top, jexit)
            call patch_target(j, prog%nc + 1)
        else if (syms(id)%ty == TY_DT .and. syms(id)%rank == 0) then
            c = new_node(N_NAME, at_line, at_col)
            nodes(c)%name = name
            call finalize_obj(c, syms(id)%dt, 0)
        else if (syms(id)%ty == TY_DT) then
            c = new_node(N_NAME, at_line, at_col)
            nodes(c)%name = name
            j = 0
            if (syms(id)%is_alloc) then
                v = gen_expr(alloc_call(name))
                j = emit(OP_JMPF, 0, v%slot, 0, 0, 0, at_line, at_col)
            end if
            call finalize_arr(c, syms(id)%dt)
            if (j /= 0) call patch_target(j, prog%nc + 1)
        end if
        if (pc < 0) continue
    end subroutine finalize_entity

    function alloc_call(name) result(c)
        character(*), intent(in) :: name
        integer :: c, a
        c = new_node(N_CALL, at_line, at_col)
        nodes(c)%name = 'allocated'
        a = new_node(N_NAME, at_line, at_col)
        nodes(a)%name = name
        call add_kid(c, a)
    end function alloc_call

    ! The target t (type dt) of the user's assignment is finalized first.
    recursive subroutine finalize_target(t, dt)
        integer, intent(in) :: t, dt
        integer :: id, j
        type(val_t) :: v
        if (rank_of(t) == 0) then
            call finalize_obj(t, dt, 0)
            return
        end if
        j = 0
        if (nodes(t)%kind == N_NAME) then
            id = lookup(nodes(t)%name)
            if (syms(id)%is_alloc) then
                v = gen_expr(alloc_call(nodes(t)%name))
                j = emit(OP_JMPF, 0, v%slot, 0, 0, 0, at_line, at_col)
            end if
        end if
        call finalize_arr(t, dt)
        if (j /= 0) call patch_target(j, prog%nc + 1)
    end subroutine finalize_target

    ! Local variable name of type dt is finalized on leaving its procedure
    ! (or BLOCK), unless it is saved.
    subroutine register_local(name, dt, poly, attrs)
        character(*), intent(in) :: name
        integer, intent(in) :: dt, attrs
        logical, intent(in) :: poly
        type(name_t), allocatable :: tmp(:)
        if (nfinals_total == 0) return
        if (cur_proc == 0 .and. fin_blocks == 0) return
        if (iand(attrs, DECL_SAVE + DECL_POINTER) /= 0) return
        if (.not. needs_final(dt, poly)) return
        if (.not. allocated(finloc)) allocate (finloc(16))
        if (nfinloc == size(finloc)) then
            allocate (tmp(2*nfinloc))
            tmp(1:nfinloc) = finloc(1:nfinloc)
            call move_alloc(tmp, finloc)
        end if
        nfinloc = nfinloc + 1
        finloc(nfinloc)%s = name
    end subroutine register_local

    ! The local variables after mark are finalized, the last declared first.
    recursive subroutine finalize_locals(mark)
        integer, intent(in) :: mark
        integer :: k
        do k = nfinloc, mark + 1, -1
            call finalize_entity(finloc(k)%s)
        end do
    end subroutine finalize_locals

    ! A function result (hidden structure name, type dt) to finalize after
    ! the statement.
    subroutine pend_result(name, dt)
        character(*), intent(in) :: name
        integer, intent(in) :: dt
        type(name_t), allocatable :: tmp(:)
        integer, allocatable :: itmp(:)
        if (.not. allocated(pend_fin)) allocate (pend_fin(8), pend_fin_dt(8))
        if (npend_fin == size(pend_fin)) then
            allocate (tmp(2*npend_fin), itmp(2*npend_fin))
            tmp(1:npend_fin) = pend_fin(1:npend_fin)
            itmp(1:npend_fin) = pend_fin_dt(1:npend_fin)
            call move_alloc(tmp, pend_fin)
            call move_alloc(itmp, pend_fin_dt)
        end if
        npend_fin = npend_fin + 1
        pend_fin(npend_fin)%s = name
        pend_fin_dt(npend_fin) = dt
    end subroutine pend_result

    recursive subroutine flush_results(mark)
        integer, intent(in) :: mark
        integer :: k, n, top
        character(:), allocatable :: nm
        integer :: dt
        top = npend_fin
        do k = mark + 1, top
            nm = pend_fin(k)%s
            dt = pend_fin_dt(k)
            n = new_node(N_NAME, at_line, at_col)
            nodes(n)%name = nm
            call finalize_obj(n, dt, 0)
        end do
        npend_fin = mark
    end subroutine flush_results

    ! Whether dummy i (a leaf) of pid belongs to an INTENT(OUT) structure
    ! that is finalized on entry (and made undefined after that).
    logical function final_out(pid, i) result(yes)
        integer, intent(in) :: pid, i
        integer :: j
        yes = .false.
        if (nfinals_total == 0) return
        do j = 1, procs(pid)%ono
            if (procs(pid)%odt(j) == 0 .or. procs(pid)%ointent(j) /= INTENT_OUT) cycle
            if (i < procs(pid)%ofirst(j) .or. i >= procs(pid)%ofirst(j) + dtypes(procs(pid)%odt(j))%nleaf) cycle
            yes = fin_static(procs(pid)%odt(j))
        end do
    end function final_out

    ! Whether call statement s has an array argument.
    logical function has_array_arg(s) result(yes)
        integer, intent(in) :: s
        integer :: i, k
        yes = .false.
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
            if (rank_of(k) > 0) yes = .true.
        end do
    end function has_array_arg

    ! CALL of an elemental subroutine with array arguments (whole arrays of
    ! rank 1): a call for each element, in order.
    recursive subroutine gen_elemental_call(s)
        integer, intent(in) :: s
        integer :: i, k, a1, iv, top, jexit, s2, e, off, x, kw
        integer, allocatable :: offs(:)
        character(:), allocatable :: tname
        call locate(s)
        a1 = 0
        allocate (offs(nkids(s)))
        offs = 0
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
            if (rank_of(k) == 0) cycle
            if (rank_of(k) /= 1) call error_at(k, 'array arguments of ELEMENTAL subroutines of rank above 1 '// &
                                               'are not supported yet')
            if (nodes(k)%kind /= N_NAME) then
                ! An expression (or section): its value, in a hidden array.
                tname = array_temp(k)
                e = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
                nodes(e)%name = tname
                if (nodes(kid(s, i))%kind == N_KWARG) then
                    nodes(kid(s, i))%a = e
                else
                    nodes(s)%kids(i) = e
                end if
                k = e
            end if
            if (a1 == 0) then
                a1 = k
            else
                ! The offset of its elements from those of the first array.
                off = hidden_handle()
                x = new_node(N_BINARY, at_line, at_col)
                nodes(x)%op = OP_SUB
                nodes(x)%a = bound_call('lbound', nodes(k)%name)
                nodes(x)%b = bound_call('lbound', nodes(a1)%name)
                call emit_assignment(name_node_of(off), x)
                offs(i) = off
            end if
        end do
        call loop_begin(nodes(a1)%name, iv, top, jexit)
        s2 = new_node(N_CALL_STMT, nodes(s)%line, nodes(s)%col)
        nodes(s2)%name = nodes(s)%name
        do i = 1, nkids(s)
            k = kid(s, i)
            kw = 0
            if (nodes(k)%kind == N_KWARG) then
                kw = k
                k = nodes(k)%a
            end if
            if (rank_of(k) > 0) then
                if (offs(i) == 0) then
                    e = element_of(nodes(k)%name, iv)
                else
                    e = new_node(N_CALL, at_line, at_col)
                    nodes(e)%name = nodes(k)%name
                    x = new_node(N_BINARY, at_line, at_col)
                    nodes(x)%op = OP_ADD
                    nodes(x)%a = name_node_of(iv)
                    nodes(x)%b = name_node_of(offs(i))
                    call add_kid(e, x)
                end if
            else
                e = k
            end if
            if (kw /= 0) then
                x = new_node(N_KWARG, nodes(kw)%line, nodes(kw)%col)
                nodes(x)%name = nodes(kw)%name
                nodes(x)%a = e
                e = x
            end if
            call add_kid(s2, e)
        end do
        call gen_stmt(s2)
        call loop_end(iv, top, jexit)
    end subroutine gen_elemental_call

    ! A hidden ALLOCATABLE array of rank 1 holding the value of expression k.
    recursive function array_temp(k) result(tname)
        integer, intent(in) :: k
        character(:), allocatable :: tname
        integer :: e, shape, r, ty
        logical :: keep
        ty = value_type(k)
        call locate(k)
        if (ty == TY_DT .or. ty == TY_STR .or. ty == TY_NONE) &
            call error_at(k, 'this array argument of an ELEMENTAL subroutine must be a variable (for now)')
        nhidden = nhidden + 1
        tname = '$ea'//int_str(int(nhidden, i8))
        e = new_node(N_ENTITY, at_line, at_col)
        nodes(e)%name = tname
        shape = new_node(N_SHAPE, at_line, at_col)
        r = new_node(N_RANGE, at_line, at_col)
        call add_kid(shape, r)
        keep = static_decl
        static_decl = .false.
        call declare_array(e, tname, ty, shape, .false., .true.)
        static_decl = keep
        e = new_node(N_NAME, at_line, at_col)
        nodes(e)%name = tname
        call emit_assignment(e, k)
    end function array_temp

    ! Whether declaration s (ALLOCATABLE) declares only scalars, which are
    ! handles like pointers.
    logical function alloc_scalars(s) result(yes)
        integer, intent(in) :: s
        integer :: i
        yes = nodes(s)%b == 0
        do i = 1, nkids(s)
            if (nodes(kid(s, i))%b /= 0) yes = .false.
        end do
    end function alloc_scalars

    ! The declared type of CLASS array n (a whole array), or 0.
    integer function class_array_dt(n) result(dt)
        integer, intent(in) :: n
        integer :: id
        dt = 0
        if (nodes(n)%kind /= N_NAME) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (.not. is_class_array(id)) return
        dt = syms(id)%ptr_dt
    end function class_array_dt

    ! Whether symbol id is a CLASS array (an array of handles with an alias).
    logical function is_class_array(id) result(yes)
        integer, intent(in) :: id
        yes = .false.
        if (syms(id)%rank == 0 .or. syms(id)%ptr_dt == 0) return
        yes = lookup(syms(id)%name//'$h') > 0
    end function is_class_array

    ! CLASS(t), ALLOCATABLE :: name(:): an array of handles, and its alias
    ! name$h for the handles themselves.
    subroutine declare_class_array(e, s, dt, attrs)
        integer, intent(in) :: e, s, dt, attrs
        integer :: shape, id, k
        shape = nodes(e)%b
        if (shape == 0) shape = nodes(s)%b
        call locate(e)
        if (nkids(shape) /= 1) call error('CLASS arrays of rank above 1 are not supported yet')
        if (iand(attrs, DECL_POINTER) /= 0) call error('arrays of pointers to derived types are not supported yet')
        if (dtypes(dt)%heap == 0) call error('CLASS variables of '//dt_name(dt)//' are not supported yet, since '// &
                                             'it has ALLOCATABLE or POINTER components')
        call declare_array(e, nodes(e)%name, TY_I8, shape, .false., .true.)
        id = lookup(nodes(e)%name)
        syms(id)%ptr_dt = dt
        syms(id)%is_class = .true.
        k = add_symbol(nodes(e)%name//'$h', TY_I8, 0, .false.)
        syms(k)%rank = syms(id)%rank
        syms(k)%arr = syms(id)%arr
        syms(k)%is_alloc = .true.
        call set_access(nodes(e)%name, attrs)
    end subroutine declare_class_array

    ! A call of LBOUND or UBOUND (name) of array arr along dimension 1.
    integer function bound_call(name, arr) result(c)
        character(*), intent(in) :: name, arr
        integer :: a, d
        c = new_node(N_CALL, at_line, at_col)
        nodes(c)%name = name
        a = new_node(N_NAME, at_line, at_col)
        nodes(a)%name = arr
        call add_kid(c, a)
        d = new_node(N_INT, at_line, at_col)
        nodes(d)%name = '1'
        nodes(d)%ival = 1
        call add_kid(c, d)
    end function bound_call

    ! Element arr(i) for hidden index symbol iv.
    integer function element_of(arr, iv) result(c)
        character(*), intent(in) :: arr
        integer, intent(in) :: iv
        c = new_node(N_CALL, at_line, at_col)
        nodes(c)%name = arr
        call add_kid(c, name_node_of(iv))
    end function element_of

    ! A loop over the elements of rank-1 array arr: iv is the index.
    recursive subroutine loop_begin(arr, iv, top, jexit)
        character(*), intent(in) :: arr
        integer, intent(out) :: iv, top, jexit
        integer :: hv, pc
        type(val_t) :: c
        iv = hidden_handle()
        hv = hidden_handle()
        call emit_assignment(name_node_of(iv), bound_call('lbound', arr))
        call emit_assignment(name_node_of(hv), bound_call('ubound', arr))
        top = prog%nc + 1
        c = temp(TY_L)
        pc = emit(OP_ILE, c%slot, syms(iv)%slot, syms(hv)%slot, 0, 0, at_line, at_col)
        jexit = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
    end subroutine loop_begin

    subroutine loop_end(iv, top, jexit)
        integer, intent(in) :: iv, top, jexit
        integer :: pc
        type(val_t) :: one
        one = constant_int(1_i8, TY_I8)
        pc = emit(OP_IADD, syms(iv)%slot, syms(iv)%slot, one%slot, 0, 8, at_line, at_col)
        pc = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        call patch_target(pc, top)
        call patch_target(jexit, prog%nc + 1)
    end subroutine loop_end

    ! ALLOCATE or DEALLOCATE of the handles of CLASS array (alias) hname.
    recursive subroutine alloc_handles(kind, hname, item)
        integer, intent(in) :: kind, item
        character(*), intent(in) :: hname
        integer :: s2, r, i
        s2 = new_node(kind, at_line, at_col)
        nodes(s2)%name = ''
        if (kind == N_ALLOCATE) then
            r = new_node(N_CALL, nodes(item)%line, nodes(item)%col)
            nodes(r)%name = hname
            do i = 1, nkids(item)
                call add_kid(r, kid(item, i))
            end do
        else
            r = new_node(N_NAME, at_line, at_col)
            nodes(r)%name = hname
        end if
        call add_kid(s2, r)
        call gen_allocate(s2)
    end subroutine alloc_handles

    ! A static array of structures k (of type dt) passed to a CLASS array
    ! dummy: an array of handles to copies of its elements (returned), copied
    ! back (if back) and freed after the call.
    recursive integer function array_heap_copy(k, dt, back) result(h)
        integer, intent(in) :: k, dt
        logical, intent(in) :: back
        integer :: e, shape, r, id, iv, top, jexit, hid, rng
        character(:), allocatable :: tname
        logical :: keep
        nhidden = nhidden + 1
        tname = '$ka'//int_str(int(nhidden, i8))
        e = new_node(N_ENTITY, at_line, at_col)
        nodes(e)%name = tname
        shape = new_node(N_SHAPE, at_line, at_col)
        r = new_node(N_RANGE, at_line, at_col)
        call add_kid(shape, r)
        keep = static_decl
        static_decl = .false.
        call declare_array(e, tname, TY_I8, shape, .false., .true.)
        static_decl = keep
        id = lookup(tname)
        ! Its bounds are those of k.
        r = new_node(N_CALL, at_line, at_col)
        rng = new_node(N_RANGE, at_line, at_col)
        nodes(rng)%a = bound_call('lbound', nodes(k)%name)
        nodes(rng)%b = bound_call('ubound', nodes(k)%name)
        call add_kid(r, rng)
        call alloc_handles(N_ALLOCATE, tname, r)
        call loop_begin(tname, iv, top, jexit)
        hid = hidden_handle()
        call new_object(hid, dt)
        call emit_assignment(heap_element(dt, name_node_of(hid)), element_of(nodes(k)%name, iv))
        call emit_assignment(element_of(tname, iv), name_node_of(hid))
        call loop_end(iv, top, jexit)
        if (ncopyback == size(copybacks)) call error('too many values are passed to CLASS dummies at once')
        ncopyback = ncopyback + 1
        copybacks(ncopyback)%hsym = id
        copybacks(ncopyback)%actual = k
        copybacks(ncopyback)%dt = dt
        copybacks(ncopyback)%arr = .true.
        copybacks(ncopyback)%any = .false.
        copybacks(ncopyback)%back = back .and. struct_variable(k)
        h = name_node_of(id)
    end function array_heap_copy

    ! After the call: the elements copied back, the copies freed.
    recursive subroutine finish_array_copy(cb)
        type(copyback_t), intent(in) :: cb
        integer :: iv, top, jexit, pc
        character(:), allocatable :: tname
        type(val_t) :: v
        tname = syms(cb%hsym)%name
        call loop_begin(tname, iv, top, jexit)
        if (cb%back) call emit_assignment(element_of(nodes(cb%actual)%name, iv), &
                                          heap_element(cb%dt, element_of(tname, iv)))
        v = gen_expr(element_of(tname, iv))
        pc = emit(OP_HFREE, 0, dtypes(cb%dt)%root, v%slot, 0, 0, at_line, at_col)
        call loop_end(iv, top, jexit)
        call alloc_handles(N_DEALLOCATE, tname, 0)
    end subroutine finish_array_copy

    ! CLASS(*), ALLOCATABLE or POINTER variables: their value, 0 when
    ! unallocated (or null).
    subroutine declare_any(s)
        integer, intent(in) :: s
        integer :: i, e, attrs, id, pc, slot
        attrs = int(nodes(s)%ival)
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            if (is_dummy_or_result(nodes(e)%name)) cycle
            if (iand(attrs, DECL_ALLOCATABLE + DECL_POINTER) == 0) &
                call error('CLASS(*) "'//nodes(e)%name//'" must be a dummy argument, ALLOCATABLE or a POINTER')
            if (nodes(e)%b /= 0 .or. nodes(s)%b /= 0) call error('arrays of CLASS(*) are not supported yet')
            if (find_in_scope(cur_scope, nodes(e)%name) > 0) call error('"'//nodes(e)%name//'" is already declared')
            slot = new_slot(BANK_INT, nodes(e)%name, .true., ival=0_i8)
            if (cur_proc > 0 .and. iand(attrs, DECL_SAVE) == 0) &
                pc = emit(OP_MOVI, slot, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, at_line, at_col)
            id = add_symbol(nodes(e)%name, TY_I8, slot, .false.)
            syms(id)%is_any = .true.
            syms(id)%is_alloc = iand(attrs, DECL_ALLOCATABLE) /= 0
            syms(id)%is_pointer = iand(attrs, DECL_POINTER) /= 0
            call set_access(nodes(e)%name, attrs)
        end do
    end subroutine declare_any

    ! TYPE(t), POINTER variable: its handle, an INTEGER (0 when null).
    subroutine declare_dtptr(e, name, dt)
        integer, intent(in) :: e, dt
        character(*), intent(in) :: name
        integer :: slot, id, pc
        if (nodes(e)%b /= 0) call error_at(e, 'arrays of pointers to derived types are not supported yet')
        if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) call error_at(e, 'a pointer is initialized with "=> null()"')
        if (dtypes(dt)%heap == 0) call error_at(e, 'pointers and CLASS variables of '//dt_name(dt)// &
                                                ' are not supported yet, since it has ALLOCATABLE or POINTER components')
        if (nodes(e)%a /= 0) then
            slot = new_slot(BANK_INT, name, .true., ival=0_i8)
            if (.not. static_decl) pc = emit(OP_MOVI, slot, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, &
                                             at_line, at_col)
        else
            slot = new_slot(BANK_INT, name, .false.)
            if (.not. static_decl) pc = emit(OP_UNDEF, 0, slot, BANK_INT, 0, 0, at_line, at_col)
        end if
        id = add_symbol(name, TY_DT, slot, .false.)
        syms(id)%dt = dt
        syms(id)%is_pointer = .true.
        syms(id)%ptr_dt = dt
        id = add_symbol(name//'$h', TY_I8, slot, .false.)
        syms(id)%ptr_dt = dt
    end subroutine declare_dtptr

    ! p => q for pointers to type dt: handles.
    recursive subroutine gen_dt_ptr_assign(h, dt, v)
        integer, intent(in) :: h, dt, v
        integer :: hv, vdt, z, id
        call locate(v)
        id = lookup(nodes(h)%name)
        if (syms(id)%intent_in) call error('cannot change the association of an INTENT(IN) pointer')
        if (nodes(v)%kind == N_CALL .and. nodes(v)%name == 'null') then
            z = new_node(N_INT, nodes(v)%line, nodes(v)%col)
            nodes(z)%name = '0'
            call emit_assignment(h, z)
            return
        end if
        hv = dt_handle(v, vdt)
        if (hv == 0) then
            if (is_struct(v, vdt)) call error('pointing to a '//dt_name(vdt)//' variable is not supported yet; '// &
                                              'only to objects allocated through pointers')
            call error('the target of a pointer to '//dt_name(dt)//' must be such a pointer or null()')
        end if
        if (syms(id)%is_class) then
            if (.not. extends_type(vdt, dt)) call error('a CLASS('//dtypes(dt)%name//') pointer cannot point to a '// &
                                                        dt_name(vdt))
        else if (vdt /= dt) then
            call error('a pointer to '//dt_name(dt)//' cannot point to a '//dt_name(vdt))
        end if
        call emit_assignment(h, hv)
    end subroutine gen_dt_ptr_assign

    ! ALLOCATE(p) for a pointer to type dt: a new object at the end of the
    ! heap, with the type's default values.
    recursive subroutine heap_new(h, dt)
        integer, intent(in) :: h, dt
        integer :: m, one, el
        type(sref_t) :: sr
        logical :: found
        call locate(h)
        if (dtypes(dt)%abstract) call error('cannot allocate an object of ABSTRACT '//dt_name(dt))
        one = hidden_handle()
        call new_object(one, dt)
        el = name_node_of(one)
        call emit_assignment(h, el)
        el = heap_element(dt, name_node_of(one))
        call resolve(el, sr, found)
        do m = 1, dtypes(dt)%nleaf
            if (dtypes(dt)%leaves(m)%init_slot /= 0) &
                call emit_assignment(leaf_node(sr, m), constant_node(dtypes(dt)%leaves(m)))
        end do
    end subroutine heap_new

    subroutine add_binding(dt, d)
        integer, intent(in) :: dt, d
        integer :: k, i
        type(tgen_t), allocatable :: gtmp(:)
        type(name_t), allocatable :: ntmp(:)
        if (nodes(d)%ival == 8) then
            if (.not. allocated(dtypes(dt)%finals)) allocate (dtypes(dt)%finals(0))
            do i = 1, nkids(d)
                ntmp = [dtypes(dt)%finals, name_t(nodes(kid(d, i))%name)]
                call move_alloc(ntmp, dtypes(dt)%finals)
            end do
            dtypes(dt)%fin_node = d
            nfinals_total = nfinals_total + 1
            return
        end if
        if (nodes(d)%ival == 4) then
            ! GENERIC :: name => bindings (more of them, for an inherited one).
            ntgens_total = ntgens_total + 1
            k = 0
            do i = 1, dtypes(dt)%ntgen
                if (dtypes(dt)%tgens(i)%name == nodes(d)%name) k = i
            end do
            if (k == 0) then
                if (.not. allocated(dtypes(dt)%tgens)) allocate (dtypes(dt)%tgens(4))
                if (dtypes(dt)%ntgen == size(dtypes(dt)%tgens)) then
                    allocate (gtmp(2*dtypes(dt)%ntgen))
                    gtmp(1:dtypes(dt)%ntgen) = dtypes(dt)%tgens(1:dtypes(dt)%ntgen)
                    call move_alloc(gtmp, dtypes(dt)%tgens)
                end if
                dtypes(dt)%ntgen = dtypes(dt)%ntgen + 1
                k = dtypes(dt)%ntgen
                dtypes(dt)%tgens(k)%name = nodes(d)%name
                allocate (dtypes(dt)%tgens(k)%names(0))
            end if
            do i = 1, nkids(d)
                ntmp = [dtypes(dt)%tgens(k)%names, name_t(nodes(kid(d, i))%name)]
                call move_alloc(ntmp, dtypes(dt)%tgens(k)%names)
            end do
            return
        end if
        do k = 1, dtypes(dt)%nbind
            if (dtypes(dt)%binds(k)%name == nodes(d)%name) then
                if (.not. dtypes(dt)%binds(k)%inherited) call error('binding "'//nodes(d)%name//'" is given twice')
                ! Overriding the parent's binding.
                if (iand(int(nodes(d)%ival), 2) /= 0) &
                    call error('binding "'//nodes(d)%name//'" of the parent type cannot become DEFERRED')
                call set_binding(dt, k, d)
                return
            end if
        end do
        do k = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(k)%name == nodes(d)%name) &
                call error('"'//nodes(d)%name//'" is both a component and a binding of '//dt_name(dt))
        end do
        dtypes(dt)%nbind = dtypes(dt)%nbind + 1
        k = dtypes(dt)%nbind
        call set_binding(dt, k, d)
    end subroutine add_binding

    subroutine set_binding(dt, k, d)
        integer, intent(in) :: dt, k, d
        dtypes(dt)%binds(k)%name = nodes(d)%name
        dtypes(dt)%binds(k)%proc = nodes(d)%name
        if (nodes(d)%a /= 0) dtypes(dt)%binds(k)%proc = nodes(nodes(d)%a)%name
        dtypes(dt)%binds(k)%deferred = iand(int(nodes(d)%ival), 2) /= 0
        if (dtypes(dt)%binds(k)%deferred) then
            if (.not. dtypes(dt)%abstract) call error('a type with a DEFERRED binding must be ABSTRACT')
            dtypes(dt)%binds(k)%proc = nodes(nodes(d)%c)%name
        end if
        dtypes(dt)%binds(k)%pass_arg = ''
        if (nodes(d)%b /= 0) dtypes(dt)%binds(k)%pass_arg = nodes(nodes(d)%b)%name
        dtypes(dt)%binds(k)%nopass = iand(int(nodes(d)%ival), 1) /= 0
        dtypes(dt)%binds(k)%inherited = .false.
        dtypes(dt)%binds(k)%scope = cur_scope
    end subroutine set_binding

    ! Through how many parent components component name of type dt is
    ! reached (1 for its own, 0 if it has none of that name).
    recursive integer function component_path_len(dt, name) result(n)
        integer, intent(in) :: dt
        character(*), intent(in) :: name
        integer :: k
        n = 0
        do k = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(k)%name == name) then
                n = 1
                return
            end if
        end do
        if (dtypes(dt)%parent == 0) return
        n = component_path_len(dtypes(dt)%parent, name)
        if (n > 0) n = n + 1
    end function component_path_len

    integer function find_tgen(dt, name) result(k)
        integer, intent(in) :: dt
        character(*), intent(in) :: name
        do k = 1, dtypes(dt)%ntgen
            if (dtypes(dt)%tgens(k)%name == name) return
        end do
        k = 0
    end function find_tgen

    ! The procedure of binding b of type dt (0 if it has none).
    integer function binding_proc(dt, b) result(pid)
        integer, intent(in) :: dt, b
        integer :: id
        pid = 0
        id = find_in_scope(dtypes(dt)%binds(b)%scope, dtypes(dt)%binds(b)%proc)
        if (id > 0) pid = syms(id)%proc
    end function binding_proc

    ! The binding of GENERIC binding g of type dt whose procedure takes
    ! arguments args (with the object at its PASS position), or ''.
    recursive function choose_tbinding(dt, g, obj, args) result(bname)
        integer, intent(in) :: dt, g, obj
        integer, intent(in) :: args(:)
        character(:), allocatable :: bname
        integer :: i, b, pid, j, k, n
        integer, allocatable :: trial(:)
        bname = ''
        do i = 1, size(dtypes(dt)%tgens(g)%names)
            b = find_binding(dt, dtypes(dt)%tgens(g)%names(i)%s)
            if (b == 0) cycle
            pid = binding_proc(dt, b)
            if (pid == 0) cycle
            if (dtypes(dt)%binds(b)%nopass .or. obj == 0) then
                trial = args
            else
                j = 1
                if (len(dtypes(dt)%binds(b)%pass_arg) > 0) then
                    do k = 1, procs(pid)%ono
                        if (procs(pid)%oname(k)%s == dtypes(dt)%binds(b)%pass_arg) j = k
                    end do
                end if
                n = size(args)
                allocate (trial(n + 1))
                if (j > 1) trial(1:min(j - 1, n)) = args(1:min(j - 1, n))
                trial(min(j, n + 1)) = obj
                if (j <= n) trial(j + 1:n + 1) = args(j:n)
            end if
            if (specific_matches(pid, trial)) then
                bname = dtypes(dt)%binds(b)%name
                return
            end if
            deallocate (trial)
        end do
    end function choose_tbinding

    integer function find_binding(dt, name) result(k)
        integer, intent(in) :: dt
        character(*), intent(in) :: name
        do k = 1, dtypes(dt)%nbind
            if (dtypes(dt)%binds(k)%name == name) return
        end do
        k = 0
    end function find_binding

    ! obj%b(args), with b a binding of obj's type, becomes a call of the bound
    ! procedure with obj as its PASS argument. The procedure is called through
    ! a hidden alias, since it may be PRIVATE to its module. n is rewritten in
    ! place (as an N_CALL, or for CALL obj%b an N_CALL_STMT); obj is the
    ! N_COMPONENT's parent designator.
    recursive subroutine rewrite_binding_call(n, comp, stmt)
        integer, intent(in) :: n, comp
        logical, intent(in) :: stmt
        type(sref_t) :: parent
        logical :: found
        integer :: dt, b, id, pid, aid, sc, j, i, npos, kw, obj, k, dt0, g
        integer, allocatable :: args(:)
        character(:), allocatable :: alias, bn
        logical :: poly, goto_ok
        goto_ok = .false.
        call resolve(nodes(comp)%a, parent, found)
        dt = parent%dt
        dt0 = dt
        b = find_binding(dt, nodes(comp)%name)
        if (b == 0) then
            ! A GENERIC binding: the specific binding that fits the arguments.
            g = find_tgen(dt, nodes(comp)%name)
            allocate (args(nkids(comp)))
            do i = 1, nkids(comp)
                args(i) = kid(comp, i)
            end do
            bn = choose_tbinding(dt, g, nodes(comp)%a, args)
            call locate(comp)
            if (len(bn) == 0) call error('no binding of generic "'//nodes(comp)%name//'" of '//dt_name(dt)// &
                                         ' matches these arguments')
            nodes(comp)%name = bn
            b = find_binding(dt, bn)
            deallocate (args)
        end if
        call locate(comp)
        if (struct_rank(parent) > 0) &
            call error('type-bound procedures of arrays of objects are not supported yet; call it for each element')
        id = find_in_scope(dtypes(dt)%binds(b)%scope, dtypes(dt)%binds(b)%proc)
        if (dtypes(dt)%binds(b)%scope == 0) id = find_in_scope(dtypes(dt)%scope, dtypes(dt)%binds(b)%proc)
        pid = 0
        if (id > 0) pid = syms(id)%proc

        if (pid == 0) call error('procedure "'//dtypes(dt)%binds(b)%proc//'", bound to "'//nodes(comp)%name// &
                                 '" of '//dt_name(dt)//', is not a procedure of the module that defines the type')
        alias = '$'//procs(pid)%name//'#'//int_str(int(pid, i8))
        if (find_in_scope(cur_scope, alias) == 0) then
            aid = add_symbol(alias, syms(id)%ty, 0, .false.)
            sc = syms(aid)%scope
            syms(aid) = syms(id)
            syms(aid)%name = alias
            syms(aid)%scope = sc
            syms(aid)%access = 0
        end if
        obj = nodes(comp)%a
        allocate (args(nkids(comp)))
        do i = 1, nkids(comp)
            args(i) = kid(comp, i)
        end do
        nodes(n)%name = alias
        nodes(n)%a = 0
        nodes(n)%nk = 0
        if (dtypes(dt)%binds(b)%nopass) then
            do i = 1, size(args)
                call add_kid(n, args(i))
            end do
            return
        end if
        ! The PASS argument: the first dummy, or the one named.
        j = 1
        if (len(dtypes(dt)%binds(b)%pass_arg) > 0) then
            j = 0
            do i = 1, procs(pid)%ono
                if (procs(pid)%oname(i)%s == dtypes(dt)%binds(b)%pass_arg) j = i
            end do
            if (j == 0) call error('"'//procs(pid)%name//'" has no argument "'//dtypes(dt)%binds(b)%pass_arg// &
                                   '" to pass the object to')
        end if
        if (procs(pid)%ono < j) call error('procedure "'//procs(pid)%name//'", bound to "'//nodes(comp)%name// &
                                           '", needs an argument for the object, or NOPASS')
        poly = .false.
        if (procs(pid)%dptr_dt(procs(pid)%ofirst(j)) > 0) then
            ! A CLASS dummy: the object's handle, for any extension.
            if (.not. extends_type(dt, procs(pid)%dptr_dt(procs(pid)%ofirst(j)))) &
                call error('the passed-object argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                           '" must be of '//dt_name(procs(pid)%dptr_dt(procs(pid)%ofirst(j))))
            if (nodes(obj)%kind == N_CALL) poly = nodes(obj)%ival == -3
            goto_ok = .true.
        end if
        ! An inherited binding gets the parent part of the object.
        do while (.not. goto_ok .and. procs(pid)%odt(j) /= dt .and. dtypes(dt)%parent /= 0)
            k = new_node(N_COMPONENT, nodes(obj)%line, nodes(obj)%col)
            nodes(k)%name = dtypes(dt)%comps(1)%name
            nodes(k)%a = obj
            obj = k
            dt = dtypes(dt)%parent
        end do
        if (.not. goto_ok .and. (procs(pid)%odt(j) /= dt .or. procs(pid)%orank(j) /= 0)) &
            call error('the passed-object argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                       '" must be a scalar of '//dt_name(dt))
        if (poly) call new_dispatch(n, dt0, nodes(comp)%name, pid, j)
        if (.not. poly .and. dtypes(dt0)%binds(b)%deferred) &
            call error('binding "'//nodes(comp)%name//'" of '//dt_name(dt0)//' is DEFERRED, so it needs an object of '// &
                       'a type that gives it')
        if (.not. procs(pid)%oclass(j)) &
            call error('the passed-object argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                       '" must be declared CLASS('//dtypes(dt)%name//'), not TYPE('//dtypes(dt)%name//')')
        npos = 0
        do i = 1, size(args)
            if (nodes(args(i))%kind == N_KWARG) exit
            npos = npos + 1
        end do
        if (npos >= j - 1) then
            do i = 1, j - 1
                call add_kid(n, args(i))
            end do
            call add_kid(n, obj)
            do i = j, size(args)
                call add_kid(n, args(i))
            end do
        else
            do i = 1, size(args)
                call add_kid(n, args(i))
            end do
            kw = new_node(N_KWARG, nodes(comp)%line, nodes(comp)%col)
            nodes(kw)%name = procs(pid)%oname(j)%s
            nodes(kw)%a = obj
            call add_kid(n, kw)
        end if
        if (stmt .and. .not. procs(pid)%is_sub) &
            call error('"'//nodes(comp)%name//'" is a function binding; use it in an expression, not with CALL')
    end subroutine rewrite_binding_call

    ! The type-bound call n on a polymorphic object of declared type dt goes
    ! through a dispatch table (filled once every procedure is compiled).
    subroutine new_dispatch(n, dt, binding, base, pass)
        integer, intent(in) :: n, dt, base, pass
        character(*), intent(in) :: binding
        type(dispatch_t), allocatable :: tmp(:)
        type(dtab_t), allocatable :: ttmp(:)
        if (.not. allocated(dispatches)) allocate (dispatches(16))
        if (ndispatch == size(dispatches)) then
            allocate (tmp(2*ndispatch))
            tmp(1:ndispatch) = dispatches(1:ndispatch)
            call move_alloc(tmp, dispatches)
        end if
        if (.not. allocated(prog%dtabs)) allocate (prog%dtabs(16))
        if (prog%ndtabs == size(prog%dtabs)) then
            allocate (ttmp(2*prog%ndtabs))
            ttmp(1:prog%ndtabs) = prog%dtabs(1:prog%ndtabs)
            call move_alloc(ttmp, prog%dtabs)
        end if
        prog%ndtabs = prog%ndtabs + 1
        ndispatch = ndispatch + 1
        dispatches(ndispatch)%table = prog%ndtabs
        dispatches(ndispatch)%dt = dt
        dispatches(ndispatch)%base = base
        dispatches(ndispatch)%pass = pass
        dispatches(ndispatch)%binding = binding
        nodes(n)%branches = ndispatch
    end subroutine new_dispatch

    ! Whether N_COMPONENT n names a binding (not a component) of its parent's type.
    ! The interfaces of procedure pointer components, found when first used
    ! (an interface may come after the type, and refer to it).
    integer function new_ppc(name) result(k)
        character(*), intent(in) :: name
        type(name_t), allocatable :: ntmp(:)
        integer, allocatable :: itmp(:)
        if (len(name) == 0) call error('PROCEDURE() without an interface is not supported yet')
        if (.not. allocated(ppc_names)) allocate (ppc_names(0), ppc_scopes(0), ppc_pids(0))
        ntmp = [ppc_names, name_t(name)]
        call move_alloc(ntmp, ppc_names)
        itmp = [ppc_scopes, cur_scope]
        call move_alloc(itmp, ppc_scopes)
        itmp = [ppc_pids, 0]
        call move_alloc(itmp, ppc_pids)
        k = size(ppc_names)
    end function new_ppc

    integer function ppc_proc(k) result(pid)
        integer, intent(in) :: k
        integer :: saved, id
        if (ppc_pids(k) == 0) then
            saved = cur_scope
            cur_scope = ppc_scopes(k)
            id = lookup(ppc_names(k)%s)
            cur_scope = saved
            if (id > 0) ppc_pids(k) = syms(id)%proc
            if (ppc_pids(k) == 0) call error('"'//ppc_names(k)%s//'" is not an interface or a procedure with '// &
                                             'an explicit interface')
        end if
        pid = ppc_pids(k)
    end function ppc_proc

    ! The leaf (of type dt) of procedure pointer component n, or 0.
    recursive integer function ppc_leaf(n, dt) result(m)
        integer, intent(in) :: n
        integer, intent(out) :: dt
        type(sref_t) :: parent
        logical :: found
        integer :: k
        m = 0
        dt = 0
        if (nodes(n)%kind /= N_COMPONENT) return
        call resolve(nodes(n)%a, parent, found)
        if (.not. found .or. parent%dt == 0) return
        dt = parent%dt
        do k = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(k)%name == nodes(n)%name) then
                if (dtypes(dt)%comps(k)%ty /= TY_I8 .or. dtypes(dt)%comps(k)%dt /= 0) return
                if (dtypes(dt)%leaves(dtypes(dt)%comps(k)%leaf0)%pproc > 0) m = dtypes(dt)%comps(k)%leaf0
                return
            end if
        end do
    end function ppc_leaf

    ! A call obj%p(args) of procedure pointer component p (comp, a copy of
    ! the reference): n becomes a call of p's interface, with obj as the
    ! first argument unless p is NOPASS, made through p's value (c). False
    ! if p is not such a component.
    recursive logical function ppc_call(n, comp) result(yes)
        integer, intent(in) :: n, comp
        integer :: m, dt, ipid, v, i, kind0, line, col
        integer, allocatable :: args(:)
        yes = .false.
        m = ppc_leaf(comp, dt)
        if (m == 0) return
        yes = .true.
        ipid = ppc_proc(dtypes(dt)%leaves(m)%pproc)
        kind0 = nodes(n)%kind
        line = nodes(n)%line
        col = nodes(n)%col
        allocate (args(nkids(comp)))
        do i = 1, nkids(comp)
            args(i) = kid(comp, i)
        end do
        ! The value: the component itself, without arguments.
        v = new_node(N_COMPONENT, line, col)
        nodes(v)%name = nodes(comp)%name
        nodes(v)%a = nodes(comp)%a
        if (kind0 == N_CALL_STMT) then
            nodes(n)%a = 0
        else
            nodes(n)%kind = N_CALL
            nodes(n)%a = 0
            nodes(n)%b = 0
            nodes(n)%ival = 0
        end if
        nodes(n)%name = proc_alias(ipid)
        nodes(n)%nk = 0
        if (.not. dtypes(dt)%leaves(m)%nopass) then
            ! The object is passed as the first argument, which must be of its type.
            call locate(n)
            if (procs(ipid)%ono == 0) call error('the interface of procedure pointer component "'//nodes(comp)%name// &
                                                 '" has no argument for the object; declare the component NOPASS')
            if (procs(ipid)%dptr_dt(procs(ipid)%ofirst(1)) == 0 .or. .not. procs(ipid)%oclass(1)) &
                call error('the first argument of the interface of procedure pointer component "'// &
                           nodes(comp)%name//'" must be CLASS('//dtypes(dt)%name//'), or the component NOPASS')
            call add_kid(n, nodes(comp)%a)
        end if
        do i = 1, size(args)
            call add_kid(n, args(i))
        end do
        nodes(n)%c = v
        nodes(n)%branches = -5
        if (procs(ipid)%is_sub .neqv. kind0 == N_CALL_STMT) then
            call locate(n)
            if (kind0 == N_CALL_STMT) call error('"'//nodes(comp)%name//'" points to a function; use it in an '// &
                                                 'expression, not with CALL')
            call error('"'//nodes(comp)%name//'" points to a subroutine; call it with CALL')
        end if
    end function ppc_call

    recursive logical function is_binding_ref(n) result(yes)
        integer, intent(in) :: n
        type(sref_t) :: parent
        logical :: found
        integer :: k
        yes = .false.
        if (nodes(n)%kind /= N_COMPONENT) return
        if (nodes(n)%c /= 0) return
        call resolve(nodes(n)%a, parent, found)
        if (.not. found .or. parent%dt == 0) return
        do k = 1, dtypes(parent%dt)%ncomp
            if (dtypes(parent%dt)%comps(k)%name == nodes(n)%name) return
        end do
        yes = find_binding(parent%dt, nodes(n)%name) > 0 .or. find_tgen(parent%dt, nodes(n)%name) > 0
    end function is_binding_ref

    subroutine add_component(dt, cname, ty, cdt, crank, lo, ext, clen, init_slot, alloc, deferred, pointer, ptr_scalar)
        integer, intent(in) :: dt, ty, cdt, crank, clen, init_slot
        logical, intent(in) :: alloc, deferred, pointer, ptr_scalar
        character(*), intent(in) :: cname
        integer(i8), intent(in) :: lo(MAX_RANK), ext(MAX_RANK)
        type(comp_t), allocatable :: ctmp(:)
        type(leaf_t) :: lf
        integer :: c, m, r
        if (dtypes(dt)%ncomp == size(dtypes(dt)%comps)) then
            allocate (ctmp(2*dtypes(dt)%ncomp))
            ctmp(1:dtypes(dt)%ncomp) = dtypes(dt)%comps(1:dtypes(dt)%ncomp)
            call move_alloc(ctmp, dtypes(dt)%comps)
        end if
        if (crank > MAX_RANK) call error('component "'//cname//'" has too many dimensions')
        dtypes(dt)%ncomp = dtypes(dt)%ncomp + 1
        c = dtypes(dt)%ncomp
        dtypes(dt)%comps(c)%name = cname
        dtypes(dt)%comps(c)%ty = ty
        dtypes(dt)%comps(c)%dt = cdt
        dtypes(dt)%comps(c)%rank = crank
        dtypes(dt)%comps(c)%lo = lo
        dtypes(dt)%comps(c)%ext = ext
        dtypes(dt)%comps(c)%leaf0 = dtypes(dt)%nleaf + 1
        if (cdt == 0) then
            lf%path = cname
            lf%ty = ty
            lf%clen = clen
            lf%rank = crank
            lf%lo = lo
            lf%ext = ext
            lf%init_slot = init_slot
            lf%alloc = alloc
            lf%deferred = deferred
            lf%pointer = pointer
            lf%ptr_scalar = ptr_scalar
            if (deferred) lf%clen = -1
            call push_leaf_def(dt, lf)
        else
            do m = 1, dtypes(cdt)%nleaf
                lf = dtypes(cdt)%leaves(m)
                if ((lf%alloc .or. lf%pointer) .and. crank > 0) &
                    call error('array component "'//cname//'" of '//dt_name(cdt)//', which has ALLOCATABLE '// &
                               'or POINTER components, is not supported yet')
                r = lf%rank
                if (r + crank > MAX_RANK) call error('component "'//cname//'" has too many dimensions')
                lf%path = cname//'%'//dtypes(cdt)%leaves(m)%path
                lf%lo(r + 1:r + crank) = lo(1:crank)
                lf%ext(r + 1:r + crank) = ext(1:crank)
                lf%rank = r + crank
                call push_leaf_def(dt, lf)
            end do
        end if
        dtypes(dt)%comps(c)%nleaf = dtypes(dt)%nleaf - dtypes(dt)%comps(c)%leaf0 + 1
    end subroutine add_component

    subroutine push_leaf_def(dt, lf)
        integer, intent(in) :: dt
        type(leaf_t), intent(in) :: lf
        type(leaf_t), allocatable :: ltmp(:)
        if (dtypes(dt)%nleaf == size(dtypes(dt)%leaves)) then
            allocate (ltmp(2*dtypes(dt)%nleaf))
            ltmp(1:dtypes(dt)%nleaf) = dtypes(dt)%leaves(1:dtypes(dt)%nleaf)
            call move_alloc(ltmp, dtypes(dt)%leaves)
        end if
        dtypes(dt)%nleaf = dtypes(dt)%nleaf + 1
        dtypes(dt)%leaves(dtypes(dt)%nleaf) = lf
    end subroutine push_leaf_def

    ! TYPE(t) declarations of variables.
    subroutine declare_dt(s)
        integer, intent(in) :: s
        integer :: dt, i, e, shape, attrs, id, pc
        character(:), allocatable :: name
        call locate(s)
        if (nodes(s)%name == '*') then
            call declare_any(s)
            return
        end if
        dt = find_type(nodes(s)%name)
        attrs = int(nodes(s)%ival)
        if (iand(attrs, DECL_PARAMETER) /= 0) call error('PARAMETERs of derived type are not supported yet')
        if (iand(attrs, DECL_POINTER) /= 0 .or. &
            (iand(attrs, DECL_CLASS) /= 0 .and. iand(attrs, DECL_ALLOCATABLE) /= 0) .or. &
            (iand(attrs, DECL_ALLOCATABLE) /= 0 .and. alloc_scalars(s))) then
            do i = 1, nkids(s)
                e = kid(s, i)
                call locate(e)
                if (is_dummy_or_result(nodes(e)%name)) cycle
                if (find_in_scope(cur_scope, nodes(e)%name) > 0) call error('"'//nodes(e)%name//'" is already declared')
                static_decl = cur_proc == 0 .or. iand(attrs, DECL_SAVE) /= 0 .or. nodes(e)%a /= 0
                if (iand(attrs, DECL_ALLOCATABLE) /= 0 .and. iand(attrs, DECL_CLASS) /= 0 .and. &
                    (nodes(e)%b /= 0 .or. nodes(s)%b /= 0)) then
                    call declare_class_array(e, s, dt, attrs)
                    call register_local(nodes(e)%name, dt, .true., attrs)
                    cycle
                end if
                if (iand(attrs, DECL_ALLOCATABLE) /= 0) then
                    ! A polymorphic allocatable: a handle that starts unallocated (0).
                    if (nodes(e)%b /= 0 .or. nodes(s)%b /= 0) &
                        call error('arrays of CLASS variables are not supported yet')
                    nodes(e)%a = new_node(N_CALL, nodes(e)%line, nodes(e)%col)
                    nodes(nodes(e)%a)%name = 'null'
                    nodes(e)%ival = 1
                    static_decl = .true.
                end if
                call declare_dtptr(e, nodes(e)%name, dt)
                id = lookup(nodes(e)%name)
                syms(id)%is_class = iand(attrs, DECL_CLASS) /= 0
                syms(id)%is_pointer = iand(attrs, DECL_POINTER) /= 0
                syms(id)%is_alloc = iand(attrs, DECL_ALLOCATABLE) /= 0
                if (iand(attrs, DECL_ALLOCATABLE) /= 0) &
                    call register_local(nodes(e)%name, dt, iand(attrs, DECL_CLASS) /= 0, attrs)
                if (cur_proc > 0 .and. iand(attrs, DECL_ALLOCATABLE) /= 0) then
                    ! Unallocated on each entry.
                    pc = emit(OP_MOVI, syms(id)%slot, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, &
                              at_line, at_col)
                end if
                call set_access(nodes(e)%name, attrs)
            end do
            return
        end if
        if (iand(attrs, DECL_CLASS) /= 0) then
            do i = 1, nkids(s)
                if (.not. is_dummy_or_result(nodes(kid(s, i))%name)) &
                    call error_at(kid(s, i), 'CLASS variable "'//nodes(kid(s, i))%name//'" must be a dummy '// &
                                  'argument, ALLOCATABLE or a POINTER')
            end do
        end if
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            name = nodes(e)%name
            if (is_dummy_or_result(name)) cycle
            if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                call error('"'//name//'" is not a dummy argument, so it cannot have INTENT')
            if (find_in_scope(cur_scope, name) > 0) call error('"'//name//'" is already declared')
            if (nodes(e)%a /= 0) call error('initializing a derived-type variable in its declaration is '// &
                                            'not supported yet; assign it in the executable part')
            shape = nodes(e)%b
            if (shape == 0) shape = nodes(s)%b
            static_decl = cur_proc == 0 .or. iand(attrs, DECL_SAVE) /= 0
            if (in_pure() .and. iand(attrs, DECL_SAVE) /= 0) &
                call error('local variable "'//name//'" of '//unit_name()//' cannot have SAVE')
            call declare_dt_var(name, dt, shape, iand(attrs, DECL_ALLOCATABLE) /= 0)
            call set_access(name, attrs)
            call set_protected(name, attrs)
            call register_local(name, dt, .false., attrs)
        end do
    end subroutine declare_dt

    ! A variable of type dt: its symbol and one hidden variable per leaf.
    subroutine declare_dt_var(name, dt, shape, is_alloc)
        character(*), intent(in) :: name
        integer, intent(in) :: dt, shape
        logical, intent(in) :: is_alloc
        integer :: r, ndef, id, m
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK)
        r = 0
        lo = 1
        ext = 0
        ndef = 0
        if (shape /= 0) then
            r = nkids(shape)
            call constant_shape(shape, name, lo, ext, ndef)
            if (is_alloc .and. ndef /= r) call error('ALLOCATABLE array "'//name//'" must have a deferred shape, such as (:)')
            if (.not. is_alloc .and. ndef > 0) call error('array "'//name//'" with a deferred shape (:) must be ALLOCATABLE')
        else if (is_alloc) then
            call error('ALLOCATABLE scalars are not supported yet; "'//name//'" needs a shape such as (:)')
        end if
        id = add_symbol(name, TY_DT, 0, .false.)
        syms(id)%dt = dt
        syms(id)%rank = r
        syms(id)%is_alloc = is_alloc
        do m = 1, dtypes(dt)%nleaf
            call make_leaf(name//'%'//dtypes(dt)%leaves(m)%path, dtypes(dt)%leaves(m), r, lo, ext, is_alloc)
        end do
    end subroutine declare_dt_var

    ! The hidden variable for leaf lf of a variable of rank r with bounds
    ! olo, oext. Default values are set at startup (or on entry, in a procedure).
    subroutine make_leaf(full, lf, r, olo, oext, is_alloc)
        character(*), intent(in) :: full
        type(leaf_t), intent(in) :: lf
        integer, intent(in) :: r
        integer(i8), intent(in) :: olo(MAX_RANK), oext(MAX_RANK)
        logical, intent(in) :: is_alloc
        integer :: total, slot, arr, id, pc
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK), n
        total = lf%rank + r
        if (total > MAX_RANK) call error('"'//full//'" would have more than 15 dimensions')
        if (lf%alloc .and. r > 0) &
            call error('arrays of a derived type with ALLOCATABLE array components are not supported yet')
        if (lf%pointer .and. r > 0) &
            call error('arrays of a derived type with POINTER components are not supported yet')
        if (lf%pointer) then
            arr = new_array(full, lf%rank)
            call set_array_type(arr, lf%ty)
            if (lf%ty == TY_STR) prog%arrays(arr)%clen = lf%clen
            prog%arrays(arr)%is_pointer = .true.
            if (.not. static_decl) pc = emit(OP_PNULLIFY, 0, arr, 0, 0, 0, at_line, at_col)
            id = add_symbol(full, lf%ty, 0, .false.)
            syms(id)%rank = lf%rank
            syms(id)%arr = arr
            syms(id)%is_pointer = .true.
            syms(id)%ptr_scalar = lf%ptr_scalar
            return
        end if
        if (lf%alloc) then
            arr = new_array(full, lf%rank)
            call set_array_type(arr, lf%ty)
            if (lf%ty == TY_STR) prog%arrays(arr)%clen = lf%clen
            prog%arrays(arr)%is_allocatable = .true.
            if (.not. static_decl) pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
            id = add_symbol(full, lf%ty, 0, .false.)
            syms(id)%rank = lf%rank
            syms(id)%arr = arr
            syms(id)%is_alloc = .true.
            return
        end if
        if (total == 0 .and. lf%deferred) then
            slot = new_slot(BANK_CHAR, full, .false., sval='')
            if (.not. static_decl) pc = emit(OP_UNDEF, 0, slot, BANK_CHAR, 0, 0, at_line, at_col)
            id = add_symbol(full, lf%ty, slot, .false.)
            syms(id)%cdeferred = .true.
            return
        end if
        if (total == 0) then
            if (lf%ty == TY_STR) then
                slot = new_slot(BANK_CHAR, full, .false., sval=repeat(' ', max(lf%clen, 0)))
            else
                slot = new_slot(bank_of(lf%ty), full, .false.)
            end if
            if (lf%init_slot /= 0) then
                if (static_decl) then
                    call copy_initial(slot, lf%init_slot, lf%ty)
                else
                    pc = emit(mov_op(lf%ty), slot, lf%init_slot, 0, 0, 0, at_line, at_col)
                end if
            else if (.not. static_decl) then
                pc = emit(OP_UNDEF, 0, slot, bank_of(lf%ty), 0, 0, at_line, at_col)
            end if
            id = add_symbol(full, lf%ty, slot, .false.)
            syms(id)%ptr_dt = lf%ptr_dt
            syms(id)%is_class = lf%is_class
            syms(id)%is_any = lf%is_any
            syms(id)%ppc_iface = lf%pproc
            return
        end if
        lo(1:lf%rank) = lf%lo(1:lf%rank)
        ext(1:lf%rank) = lf%ext(1:lf%rank)
        lo(lf%rank + 1:total) = olo(1:r)
        ext(lf%rank + 1:total) = oext(1:r)
        arr = new_array(full, total)
        call set_array_type(arr, lf%ty)
        if (lf%ty == TY_STR) prog%arrays(arr)%clen = lf%clen
        if (is_alloc) then
            prog%arrays(arr)%is_allocatable = .true.
            if (.not. static_decl) pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
        else if (static_decl) then
            prog%arrays(arr)%is_static = .true.
            prog%arrays(arr)%lo(1:total) = lo(1:total)
            prog%arrays(arr)%ext(1:total) = ext(1:total)
            if (lf%init_slot /= 0) then
                n = product(ext(1:total))
                prog%arrays(arr)%has_init = .true.
                select case (bank_of(lf%ty))
                case (BANK_INT); prog%arrays(arr)%iv = spread(prog%iinit(lf%init_slot), 1, int(n))
                case (BANK_REAL); prog%arrays(arr)%rv = spread(prog%rinit(lf%init_slot), 1, int(n))
                case (BANK_COMPLEX); prog%arrays(arr)%zv = spread(prog%zinit(lf%init_slot), 1, int(n))
                case (BANK_CHAR); prog%arrays(arr)%sv = spread(prog%cinit(lf%init_slot), 1, int(n))
                case default; prog%arrays(arr)%lv = spread(prog%linit(lf%init_slot), 1, int(n))
                end select
            end if
        else
            call allocate_constant(arr, lo, ext, total)
            if (lf%init_slot /= 0) pc = emit(OP_AFILL, 0, arr, lf%init_slot, 0, 0, at_line, at_col)
        end if
        id = add_symbol(full, lf%ty, 0, .false.)
        syms(id)%rank = total
        syms(id)%arr = arr
        syms(id)%is_alloc = is_alloc
        syms(id)%ptr_dt = lf%ptr_dt
        syms(id)%is_class = lf%is_class
        syms(id)%is_any = lf%is_any
        syms(id)%ppc_iface = lf%pproc
    end subroutine make_leaf

    subroutine copy_initial(slot, from, ty)
        integer, intent(in) :: slot, from, ty
        select case (bank_of(ty))
        case (BANK_INT); prog%iinit(slot) = prog%iinit(from); prog%idef(slot) = .true.
        case (BANK_REAL); prog%rinit(slot) = prog%rinit(from); prog%rdef(slot) = .true.
        case (BANK_COMPLEX); prog%zinit(slot) = prog%zinit(from); prog%zdef(slot) = .true.
        case (BANK_CHAR); prog%cinit(slot)%s = prog%cinit(from)%s; prog%cdef(slot) = .true.
        case default; prog%linit(slot) = prog%linit(from); prog%ldef(slot) = .true.
        end select
    end subroutine copy_initial

    ! Allocate array arr with constant bounds, at this point in the code.
    subroutine allocate_constant(arr, lo, ext, r)
        integer, intent(in) :: arr, r
        integer(i8), intent(in) :: lo(MAX_RANK), ext(MAX_RANK)
        integer :: dm, pc
        type(val_t) :: l, h
        pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
        do dm = 1, r
            l = constant_int(lo(dm), TY_I8)
            h = constant_int(lo(dm) + ext(dm) - 1, TY_I8)
            pc = emit(OP_ADIM, 0, dm, l%slot, h%slot, 0, at_line, at_col)
        end do
        pc = emit(OP_ALLOC, 0, arr, 0, 0, 0, at_line, at_col)
    end subroutine allocate_constant

    ! ------------------------------------------------------------ derived types: references
    ! Resolve designator n (a variable of derived type, an element of one, or
    ! a component reference) into sr. On return sr%dt is the type when the
    ! designator is a structure, or 0 when it is a leaf (sr%leaf_ty etc.).
    recursive subroutine resolve(n, sr, found)
        integer, intent(in) :: n
        type(sref_t), intent(out) :: sr
        logical, intent(out) :: found
        integer :: id, c, dt, k
        type(sref_t) :: parent
        logical :: pfound
        found = .false.
        sr%dt = 0
        select case (nodes(n)%kind)
        case (N_NAME, N_CALL)
            id = lookup(nodes(n)%name)
            if (id == 0) return
            if (syms(id)%ty /= TY_DT .or. syms(id)%proc > 0) return
            found = .true.
            sr%dt = syms(id)%dt
            sr%path = nodes(n)%name
            sr%nlev = 1
            sr%lev_rank(1) = syms(id)%rank
            sr%lev_node(1) = 0
            if (nodes(n)%kind == N_CALL) sr%lev_node(1) = n
            sr%base = id
        case (N_COMPONENT)
            call resolve(nodes(n)%a, parent, pfound)
            if (.not. pfound .or. parent%dt == 0) &
                call error_at(n, 'only a variable of derived type has components, such as "%'//nodes(n)%name//'"')
            dt = parent%dt
            c = 0
            do k = 1, dtypes(dt)%ncomp
                if (dtypes(dt)%comps(k)%name == nodes(n)%name) c = k
            end do
            ! An inherited component: through the parent component(s).
            do while (c == 0 .and. dtypes(dt)%parent /= 0)
                if (component_path_len(dt, nodes(n)%name) == 0) exit
                if (parent%nlev == size(parent%lev_node)) call error_at(n, 'components are nested too deeply')
                parent%nlev = parent%nlev + 1
                parent%path = parent%path//'%'//dtypes(dt)%comps(1)%name
                parent%lev_rank(parent%nlev) = 0
                parent%lev_node(parent%nlev) = 0
                dt = dtypes(dt)%parent
                parent%dt = dt
                do k = 1, dtypes(dt)%ncomp
                    if (dtypes(dt)%comps(k)%name == nodes(n)%name) c = k
                end do
            end do
            if (c == 0) call error_at(n, dt_name(dt)//' has no component "'//nodes(n)%name//'"')
            sr = parent
            found = .true.
            if (sr%nlev == size(sr%lev_node)) call error_at(n, 'components are nested too deeply')
            sr%nlev = sr%nlev + 1
            sr%path = sr%path//'%'//nodes(n)%name
            sr%lev_rank(sr%nlev) = dtypes(dt)%comps(c)%rank
            sr%lev_node(sr%nlev) = 0
            if (nkids(n) > 0) sr%lev_node(sr%nlev) = n
            sr%dt = dtypes(dt)%comps(c)%dt
            sr%leaf_ty = dtypes(dt)%comps(c)%ty
            ! A CHARACTER scalar component with one range is a substring: p%name(1:3).
            sr%substring = 0
            if (sr%dt == 0 .and. sr%leaf_ty == TY_STR .and. dtypes(dt)%comps(c)%rank == 0 .and. nkids(n) == 1) then
                if (nodes(kid(n, 1))%kind == N_RANGE) then
                    sr%substring = kid(n, 1)
                    sr%lev_node(sr%nlev) = 0
                end if
            end if
        end select
    end subroutine resolve

    ! Reference to leaf m of structure sr (or, with m = 0, to the leaf sr
    ! itself): the hidden variable with subscripts for every dimension.
    function leaf_node(sr, m) result(e)
        type(sref_t), intent(in) :: sr
        integer, intent(in) :: m
        integer :: e, lev, j, inner, sub
        logical :: explicit
        character(:), allocatable :: full
        full = sr%path
        inner = 0
        if (m > 0) then
            full = full//'%'//dtypes(sr%dt)%leaves(m)%path
            inner = dtypes(sr%dt)%leaves(m)%rank
        end if
        explicit = .false.
        do lev = 1, sr%nlev
            if (sr%lev_node(lev) /= 0) then
                explicit = .true.
                if (nkids(sr%lev_node(lev)) /= sr%lev_rank(lev)) &
                    call error_at(sr%lev_node(lev), 'this has rank '//int_str(int(sr%lev_rank(lev), i8))// &
                                  ', but '//int_str(int(nkids(sr%lev_node(lev)), i8))//' subscripts are given')
            end if
        end do
        if (.not. explicit) then
            e = new_node(N_NAME, at_line, at_col)
            nodes(e)%name = full
        else
            e = new_node(N_CALL, at_line, at_col)
            nodes(e)%name = full
            do j = 1, inner
                sub = new_node(N_RANGE, at_line, at_col)
                call add_kid(e, sub)
            end do
            do lev = sr%nlev, 1, -1
                if (sr%lev_node(lev) /= 0) then
                    do j = 1, nkids(sr%lev_node(lev))
                        call add_kid(e, kid(sr%lev_node(lev), j))
                    end do
                else
                    do j = 1, sr%lev_rank(lev)
                        sub = new_node(N_RANGE, at_line, at_col)
                        call add_kid(e, sub)
                    end do
                end if
            end do
        end if
        if (m == 0 .and. sr%substring /= 0) then
            if (nodes(e)%kind == N_NAME) then
                nodes(e)%kind = N_CALL
                call add_kid(e, sr%substring)
            else
                sub = new_node(N_SUBSTR, at_line, at_col)
                nodes(sub)%a = e
                nodes(sub)%b = sr%substring
                e = sub
            end if
        end if
    end function leaf_node

    ! Rank of the structure designated by sr (its outer, non-component dimensions).
    integer function struct_rank(sr) result(r)
        type(sref_t), intent(in) :: sr
        integer :: lev, j, k
        r = 0
        do lev = 1, sr%nlev
            if (sr%lev_node(lev) == 0) then
                r = r + sr%lev_rank(lev)
            else
                do j = 1, nkids(sr%lev_node(lev))
                    k = kid(sr%lev_node(lev), j)
                    if (nodes(k)%kind == N_RANGE) then
                        r = r + 1
                    else if (rank_of(k) > 0) then
                        r = r + 1
                    end if
                end do
            end if
        end do
    end function struct_rank

    ! Rewrite component references in the tree of statement s into references
    ! to leaf variables; references to whole structures are left as they are.
    recursive subroutine canon_tree(n)
        integer, intent(in) :: n
        integer :: i, k, r, comp
        if (n == 0) return
        ! A reference into a heap of objects is already canonical: its last
        ! subscript is a handle, not a pointer to dereference.
        if (nodes(n)%kind == N_CALL) then
            if (len(nodes(n)%name) > 6) then
                if (nodes(n)%name(1:6) == '$heap#') return
            end if
        end if
        ! Their statements are canonicalized as they are compiled, once the
        ! construct's own names exist.
        if (nodes(n)%kind == N_BLOCK) return
        if (nodes(n)%kind == N_SELECT_TYPE) then
            ! The selector, but not the blocks, whose names come later.
            if (len(nodes(n)%name) < 0) continue
            keep_pointers = .true.
            call canon_tree(nodes(n)%a)
            r = canon_leaf(nodes(n)%a)
            nodes(n)%a = r
            keep_pointers = .false.
            return
        end if
        if (nodes(n)%kind == N_PTR_ASSIGN .or. nodes(n)%kind == N_NULLIFY .or. nodes(n)%kind == N_ALLOCATE .or. &
            nodes(n)%kind == N_DEALLOCATE .or. (nodes(n)%kind == N_CALL .and. nodes(n)%name == 'associated')) then
            ! The pointers themselves, not their targets.
            keep_pointers = .true.
            call canon_fields(n)
            keep_pointers = .false.
            return
        end if
        if (nodes(n)%kind == N_ASSOCIATE) then
            do i = 1, nkids(nodes(n)%a)
                k = kid(nodes(n)%a, i)
                call canon_tree(nodes(k)%a)
                r = canon_leaf(nodes(k)%a)
                nodes(k)%a = r
            end do
            return
        end if
        if (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a /= 0) then
            comp = nodes(n)%a
            call canon_tree(nodes(comp)%a)
            nodes(comp)%a = struct_parent(nodes(comp)%a)
            if (ppc_call(n, comp)) then
                call canon_tree(n)
                return
            end if
            if (.not. is_binding_ref(comp)) &
                call error_at(comp, '"'//nodes(comp)%name//'" is not a type-bound procedure of the object')
            call rewrite_binding_call(n, comp, .true.)
        else if (nodes(n)%kind == N_COMPONENT .and. nodes(n)%c == 0) then
            ! The parent first (a pointer becomes its object), so that a
            ! binding can be told from a component.
            call canon_tree(nodes(n)%a)
            nodes(n)%a = struct_parent(nodes(n)%a)
            if (nkids(n) > 0 .or. nodes(n)%ival == -6) then
                comp = new_node(N_COMPONENT, nodes(n)%line, nodes(n)%col)
                nodes(comp) = nodes(n)
                if (ppc_call(n, comp)) then
                    call canon_tree(n)
                    return
                end if
            end if
        end if
        if (is_binding_ref(n)) then
            comp = new_node(N_COMPONENT, nodes(n)%line, nodes(n)%col)
            nodes(comp) = nodes(n)
            nodes(n)%kind = N_CALL
            call rewrite_binding_call(n, comp, .false.)
        end if
        if (nodes(n)%kind == N_COMPONENT) then
            if (nodes(n)%c /= 0) return
            call canon_tree(nodes(n)%a)
            ! The object of a pointer: p%x is the x of the object p points to.
            nodes(n)%a = struct_parent(nodes(n)%a)
            ! Subscripts may themselves be components: a%x(a%n).
            do i = 1, nkids(n)
                k = kid(n, i)
                call canon_tree(k)
                r = canon_leaf(k)
                nodes(n)%kids(i) = r
            end do
            return
        end if
        if (nodes(n)%a /= 0) then
            call canon_tree(nodes(n)%a)
            r = canon_leaf(nodes(n)%a)
            nodes(n)%a = r
        end if
        if (nodes(n)%b /= 0) then
            call canon_tree(nodes(n)%b)
            r = canon_leaf(nodes(n)%b)
            nodes(n)%b = r
        end if
        if (nodes(n)%c /= 0) then
            call canon_tree(nodes(n)%c)
            r = canon_leaf(nodes(n)%c)
            nodes(n)%c = r
        end if
        if (nodes(n)%d /= 0) then
            call canon_tree(nodes(n)%d)
            r = canon_leaf(nodes(n)%d)
            nodes(n)%d = r
        end if
        do i = 1, nkids(n)
            k = kid(n, i)
            call canon_tree(k)
            r = canon_leaf(k)
            nodes(n)%kids(i) = r
        end do
        if (implicit_pid > 0 .and. (nodes(n)%kind == N_CALL .or. &
                                    (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a == 0))) then
            i = lookup(nodes(n)%name)
            if (i > 0) then
                if (syms(i)%pslot > 0 .and. syms(i)%proc == implicit_pid) call implicit_call(n, i)
            end if
        end if
        if (ngenerics > 0 .or. ntgens_total > 0) call resolve_generic_use(n)
    end subroutine canon_tree

    recursive subroutine canon_fields(n)
        integer, intent(in) :: n
        integer :: i, k, r
        if (nodes(n)%a /= 0) then
            call canon_tree(nodes(n)%a)
            r = canon_leaf(nodes(n)%a)
            nodes(n)%a = r
        end if
        if (nodes(n)%b /= 0) then
            call canon_tree(nodes(n)%b)
            r = canon_leaf(nodes(n)%b)
            nodes(n)%b = r
        end if
        do i = 1, nkids(n)
            k = kid(n, i)
            call canon_tree(k)
            r = canon_leaf(k)
            nodes(n)%kids(i) = r
        end do
    end subroutine canon_fields

    recursive integer function canon_leaf(n) result(r)
        integer, intent(in) :: n
        type(sref_t) :: sr
        logical :: found
        r = n
        if (nodes(n)%kind == N_COMPONENT) then
            if (nodes(n)%c /= 0) then
                r = nodes(n)%c
            else
                call locate(n)
                call resolve(n, sr, found)
                if (sr%dt /= 0) return
                r = leaf_node(sr, 0)
                nodes(n)%c = r
            end if
        end if
        if (.not. keep_pointers) then
            r = deref(r)
            r = dt_deref(r)
        end if
    end function canon_leaf

    ! The parent of a component reference: a pointer to a derived type (or a
    ! pointer component) becomes the object it points to.
    recursive integer function struct_parent(a) result(r)
        integer, intent(in) :: a
        type(sref_t) :: sr
        logical :: found
        r = a
        if (nodes(a)%kind == N_COMPONENT) then
            if (nodes(a)%c /= 0) then
                r = nodes(a)%c
            else
                call resolve(a, sr, found)
                if (sr%dt /= 0) return
                r = leaf_node(sr, 0)
                nodes(a)%c = r
            end if
        end if
        r = dt_deref(r)
        if (nodes(r)%kind /= N_CALL .or. nodes(r)%ival > -2) r = a
    end function struct_parent

    ! A use of scalar pointer n becomes a reference to its element, marked
    ! (ival = -1) so that the pointer itself can be recovered.
    recursive integer function deref(n) result(r)
        integer, intent(in) :: n
        integer :: id, one
        r = n
        if (nodes(n)%kind == N_CALL .and. nodes(n)%ival /= -1) then
            ! s(i:j) of a CHARACTER scalar pointer: a substring of its element.
            id = lookup(nodes(n)%name)
            if (id == 0) return
            if (.not. syms(id)%ptr_scalar) return
            if (syms(id)%ty /= TY_STR .or. nkids(n) /= 1) &
                call error_at(n, 'scalar pointer "'//syms(id)%name//'" cannot have subscripts')
            if (nodes(kid(n, 1))%kind /= N_RANGE) &
                call error_at(n, 'scalar pointer "'//syms(id)%name//'" cannot have subscripts')
            r = new_node(N_SUBSTR, nodes(n)%line, nodes(n)%col)
            nodes(r)%b = kid(n, 1)
            one = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(one)%name = nodes(n)%name
            nodes(r)%a = deref(one)
            return
        end if
        if (nodes(n)%kind /= N_NAME) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (.not. syms(id)%ptr_scalar) return
        r = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(r)%name = nodes(n)%name
        nodes(r)%ival = -1
        one = new_node(N_INT, nodes(n)%line, nodes(n)%col)
        nodes(one)%name = '1'
        nodes(one)%ival = 1
        call add_kid(r, one)
    end function deref

    ! The pointer symbol named by n (a pointer, or a dereferenced scalar one), or 0.
    integer function pointer_of(n) result(id)
        integer, intent(in) :: n
        id = 0
        if (nodes(n)%kind == N_NAME .or. (nodes(n)%kind == N_CALL .and. nodes(n)%ival == -1)) &
            id = lookup(nodes(n)%name)
        if (id > 0) then
            if (.not. syms(id)%is_pointer) id = 0
        end if
    end function pointer_of

    ! Node n is a value of derived type: a variable, element, component,
    ! constructor or function result. dt is its type.
    recursive logical function is_struct(n, dt) result(yes)
        integer, intent(in) :: n
        integer, intent(out) :: dt
        type(sref_t) :: sr
        logical :: found
        integer :: id
        yes = .false.
        dt = 0
        select case (nodes(n)%kind)
        case (N_NAME, N_CALL, N_COMPONENT)
            if (nodes(n)%kind == N_CALL) then
                id = lookup(nodes(n)%name)
                if (id > 0) then
                    if (syms(id)%is_type) then
                        yes = .true.
                        dt = syms(id)%dt
                        return
                    end if
                    if (syms(id)%proc > 0) then
                        if (procs(syms(id)%proc)%rty == TY_DT) then
                            yes = .true.
                            dt = procs(syms(id)%proc)%rdt
                        end if
                        return
                    end if
                end if
            end if
            call resolve(n, sr, found)
            if (found .and. sr%dt /= 0) then
                yes = .true.
                dt = sr%dt
            end if
        end select
    end function is_struct

    ! A designator for the structure value n: n itself when it is a variable
    ! or part of one, otherwise a hidden variable holding the value.
    recursive subroutine struct_ref(n, sr)
        integer, intent(in) :: n
        type(sref_t), intent(out) :: sr
        logical :: found
        integer :: dt, nm
        character(:), allocatable :: name
        type(val_t) :: v
        integer :: id
        call resolve(n, sr, found)
        if (found .and. sr%dt /= 0) return
        if (.not. is_struct(n, dt)) call error_at(n, 'a value of derived type is required here')
        id = 0
        if (nodes(n)%kind == N_CALL) id = lookup(nodes(n)%name)
        if (id > 0) then
            if (syms(id)%proc > 0) then
                v = gen_user_call(n, syms(id)%proc)
                nm = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                nodes(nm)%name = last_hidden
                call resolve(nm, sr, found)
                return
            end if
        end if
        name = hidden_struct(dt)
        nm = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
        nodes(nm)%name = name
        call resolve(nm, sr, found)
        call assign_struct(sr, n)
    end subroutine struct_ref

    function hidden_struct(dt) result(name)
        integer, intent(in) :: dt
        character(:), allocatable :: name
        nhidden = nhidden + 1
        name = '$s'//int_str(int(nhidden, i8))
        static_decl = cur_proc == 0
        call declare_dt_var(name, dt, 0, .false.)
    end function hidden_struct

    subroutine emit_assignment(t, v)
        integer, intent(in) :: t, v
        integer :: a
        a = new_node(N_ASSIGN, nodes(t)%line, nodes(t)%col)
        nodes(a)%a = t
        nodes(a)%b = v
        call gen_assign(a)
    end subroutine emit_assignment

    ! x = v for a CLASS allocatable x (t, its dereferenced object): x gets a new
    ! object of v's type. False when x is not such a variable.
    recursive logical function assign_polymorphic(t, v) result(done)
        integer, intent(in) :: t, v
        integer :: h, id, vdt, pc, hd, ddt
        type(val_t) :: old
        done = .false.
        h = kid(t, 1)
        if (nodes(h)%kind /= N_NAME) return
        id = lookup(nodes(h)%name)
        if (id == 0) return
        id = lookup(nodes(h)%name(1:len(nodes(h)%name) - 2))
        if (id == 0) return
        if (.not. syms(id)%is_alloc) return
        if (assign_user) then
            ! The user's assignment: the old object is finalized first.
            assign_user = .false.
            if (needs_final(syms(id)%dt, syms(id)%is_class)) then
                call locate(t)
                call finalize_handle(h, syms(id)%dt, syms(id)%is_class)
            end if
        end if
        hd = dt_handle(v, ddt)
        if (hd /= 0) then
            ! A copy of the object, whatever its dynamic type.
            if (.not. extends_type(ddt, syms(id)%dt)) &
                call error(dt_name(ddt)//' does not extend '//dt_name(syms(id)%dt))
            if (.not. syms(id)%is_class .and. ddt /= syms(id)%dt) &
                call error('cannot assign a value of '//dt_name(ddt)//' to "'//syms(id)%name//'" of '// &
                           dt_name(syms(id)%dt))
            call locate(t)
            call copy_owned(h, hd, ddt)
            done = .true.
            return
        end if
        if (.not. is_struct(v, vdt)) call error('cannot assign a value that is not of derived type to "'// &
                                                syms(id)%name//'"')
        if (.not. extends_type(vdt, syms(id)%dt)) call error(dt_name(vdt)//' does not extend '//dt_name(syms(id)%dt))
        if (.not. syms(id)%is_class .and. vdt /= syms(id)%dt) &
            call error('cannot assign a value of '//dt_name(vdt)//' to "'//syms(id)%name//'" of '//dt_name(syms(id)%dt))
        call locate(t)
        old = gen_expr(h)
        pc = emit(OP_HFREE, 0, dtypes(vdt)%root, old%slot, 0, 0, at_line, at_col)
        call heap_new(h, vdt)
        into_object = .true.
        call emit_assignment(heap_element(vdt, h), v)
        into_object = .false.
        done = .true.
    end function assign_polymorphic

    ! t = [s1, s2, (s(i), i = 1, n), ...] for a rank-1 array t of derived
    ! type: element by element, after allocating t to the right size when it
    ! is allocatable.
    recursive subroutine assign_struct_constructor(t, cons, dt)
        integer, intent(in) :: t, cons, dt
        integer :: id, i, j, item, nplain, cnt, idx, al, loop, k, idt
        integer(i8) :: n
        call locate(t)
        if (nodes(t)%kind /= N_NAME) call error('an array constructor of derived type can only be assigned to '// &
                                                'a whole array')
        id = lookup(nodes(t)%name)
        if (syms(id)%rank /= 1) call error('an array constructor can only be assigned to an array of rank 1')
        call check_not_intent_in(id)
        if (nodes(cons)%op /= 0) call error('a type-spec in an array constructor of derived type is not supported yet')
        nplain = 0
        do i = 1, nkids(cons)
            item = kid(cons, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                do j = 1, nkids(item)
                    call check_item(kid(item, j))
                end do
            else if (rank_of(item) > 0) then
                call check_array_item(item)
            else
                call check_item(item)
                nplain = nplain + 1
            end if
        end do
        ! The number of elements: the plain items plus each implied DO's trips
        ! and the size of each array item.
        cnt = hidden_int()
        call emit_assignment(name_of(cnt), int_node(int(nplain, i8)))
        do i = 1, nkids(cons)
            item = kid(cons, i)
            if (nodes(item)%kind /= N_IMPLIED_DO .and. rank_of(item) > 0) then
                k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(k)%name = 'size'
                call add_kid(k, name_node(nodes(item)%name))
                call emit_assignment(name_of(cnt), add_node(name_of(cnt), k))
                cycle
            end if
            if (nodes(item)%kind /= N_IMPLIED_DO) cycle
            call emit_assignment(name_of(cnt), add_node(name_of(cnt), mul_node(trips_node(item), &
                                                                               int_node(int(nkids(item), i8)))))
        end do
        if (syms(id)%is_alloc) then
            ! Deallocate if allocated, then allocate with the count.
            do k = 1, dtypes(dt)%nleaf
                idt = lookup(syms(id)%name//'%'//dtypes(dt)%leaves(k)%path)
                j = emit(OP_AFREE, 0, syms(idt)%arr, 0, 0, 0, at_line, at_col)
            end do
            al = new_node(N_ALLOCATE, nodes(t)%line, nodes(t)%col)
            k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
            nodes(k)%name = nodes(t)%name
            call add_kid(k, name_of(cnt))
            call add_kid(al, k)
            call gen_allocate(al)
        else if (nkids(cons) == nplain .and. all_plain()) then
            k = syms(lookup(syms(id)%name//'%'//dtypes(dt)%leaves(1)%path))%arr
            n = prog%arrays(k)%ext(dtypes(dt)%leaves(1)%rank + 1)
            if (prog%arrays(k)%is_static .and. n /= nplain) &
                call error('the array constructor has '//int_str(int(nplain, i8))//' elements, but "'// &
                           syms(id)%name//'" has '//int_str(n))
        end if
        ! The elements, from the lower bound up.
        idx = hidden_int()
        k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
        nodes(k)%name = 'lbound'
        call add_kid(k, name_node(nodes(t)%name))
        call add_kid(k, int_node(1_i8))
        call emit_assignment(name_of(idx), k)
        do i = 1, nkids(cons)
            item = kid(cons, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                loop = new_node(N_DO, nodes(item)%line, nodes(item)%col)
                nodes(loop)%name = ''
                nodes(loop)%a = nodes(item)%a
                nodes(loop)%b = nodes(item)%b
                nodes(loop)%c = nodes(item)%c
                nodes(loop)%d = nodes(item)%d
                do j = 1, nkids(item)
                    call add_kid(loop, element_assign(kid(item, j)))
                    call add_kid(loop, step_assign())
                end do
                call gen_stmt(loop)
            else if (rank_of(item) > 0) then
                ! Each element of an array item.
                loop = new_node(N_DO, nodes(item)%line, nodes(item)%col)
                nodes(loop)%name = ''
                j = hidden_int()
                nodes(loop)%a = name_of(j)
                k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(k)%name = 'lbound'
                call add_kid(k, name_node(nodes(item)%name))
                call add_kid(k, int_node(1_i8))
                nodes(loop)%b = k
                k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(k)%name = 'ubound'
                call add_kid(k, name_node(nodes(item)%name))
                call add_kid(k, int_node(1_i8))
                nodes(loop)%c = k
                k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(k)%name = nodes(item)%name
                call add_kid(k, name_of(j))
                call add_kid(loop, element_assign(k))
                call add_kid(loop, step_assign())
                call gen_stmt(loop)
            else
                call gen_stmt(element_assign(item))
                call gen_stmt(step_assign())
            end if
        end do
    contains
        logical function all_plain()
            integer :: q
            all_plain = .true.
            do q = 1, nkids(cons)
                if (rank_of(kid(cons, q)) > 0) all_plain = .false.
            end do
        end function all_plain

        subroutine check_array_item(it)
            integer, intent(in) :: it
            integer :: idt2, aid
            if (nodes(it)%kind /= N_NAME) call error_at(it, 'an array item in an array constructor of derived '// &
                                                        'type must be a whole array variable')
            aid = lookup(nodes(it)%name)
            if (.not. is_struct(it, idt2)) call error_at(it, 'every item of this array constructor must be of '// &
                                                         dt_name(dt))
            if (idt2 /= dt) call error_at(it, 'every item of this array constructor must be of '//dt_name(dt)// &
                                          ', not '//dt_name(idt2))
            if (syms(aid)%rank /= 1) call error_at(it, 'an array item in an array constructor must have rank 1')
        end subroutine check_array_item

        subroutine check_item(it)
            integer, intent(in) :: it
            integer :: idt2
            if (nodes(it)%kind == N_IMPLIED_DO) call error_at(it, 'nested implied DO loops in an array constructor '// &
                                                              'of derived type are not supported yet')
            if (.not. is_struct(it, idt2)) call error_at(it, 'every item of this array constructor must be of '// &
                                                         dt_name(dt))
            if (idt2 /= dt) call error_at(it, 'every item of this array constructor must be of '//dt_name(dt)// &
                                          ', not '//dt_name(idt2))
            if (rank_of(it) > 0) call error_at(it, 'array items in an array constructor of derived type are not '// &
                                               'supported yet')
        end subroutine check_item

        integer function hidden_int() result(hid)
            nhidden = nhidden + 1
            hid = add_symbol('$k'//int_str(int(nhidden, i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
        end function hidden_int

        integer function name_of(hid) result(e)
            integer, intent(in) :: hid
            e = name_node(syms(hid)%name)
        end function name_of

        integer function name_node(nm) result(e)
            character(*), intent(in) :: nm
            e = new_node(N_NAME, nodes(t)%line, nodes(t)%col)
            nodes(e)%name = nm
        end function name_node

        integer function int_node(v) result(e)
            integer(i8), intent(in) :: v
            e = new_node(N_INT, nodes(t)%line, nodes(t)%col)
            nodes(e)%name = int_str(v)
            nodes(e)%ival = v
        end function int_node

        integer function add_node(x, y) result(e)
            integer, intent(in) :: x, y
            e = new_node(N_BINARY, nodes(t)%line, nodes(t)%col)
            nodes(e)%op = OP_ADD
            nodes(e)%a = x
            nodes(e)%b = y
        end function add_node

        integer function mul_node(x, y) result(e)
            integer, intent(in) :: x, y
            e = new_node(N_BINARY, nodes(t)%line, nodes(t)%col)
            nodes(e)%op = OP_MUL
            nodes(e)%a = x
            nodes(e)%b = y
        end function mul_node

        ! max((hi - lo + st) / st, 0) for an implied DO.
        integer function trips_node(it) result(e)
            integer, intent(in) :: it
            integer :: st, d, m
            st = nodes(it)%d
            if (st == 0) st = int_node(1_i8)
            d = new_node(N_BINARY, nodes(t)%line, nodes(t)%col)
            nodes(d)%op = OP_SUB
            nodes(d)%a = nodes(it)%c
            nodes(d)%b = nodes(it)%b
            d = add_node(d, st)
            m = new_node(N_BINARY, nodes(t)%line, nodes(t)%col)
            nodes(m)%op = OP_DIV
            nodes(m)%a = d
            nodes(m)%b = st
            e = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
            nodes(e)%name = 'max'
            call add_kid(e, m)
            call add_kid(e, int_node(0_i8))
        end function trips_node

        integer function element_assign(it) result(a)
            integer, intent(in) :: it
            integer :: el
            el = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
            nodes(el)%name = nodes(t)%name
            call add_kid(el, name_of(idx))
            a = new_node(N_ASSIGN, nodes(it)%line, nodes(it)%col)
            nodes(a)%a = el
            nodes(a)%b = it
        end function element_assign

        integer function step_assign() result(a)
            a = new_node(N_ASSIGN, nodes(t)%line, nodes(t)%col)
            nodes(a)%a = name_of(idx)
            nodes(a)%b = add_node(name_of(idx), int_node(1_i8))
        end function step_assign
    end subroutine assign_struct_constructor

    ! Assign structure value src to the structure designated by tr.
    recursive subroutine assign_struct(tr, src)
        type(sref_t), intent(in) :: tr
        integer, intent(in) :: src
        type(sref_t) :: sr, sub
        logical :: found
        integer :: dt, id, m, c, v
        integer, allocatable :: actual(:)
        character(len=63), allocatable :: cn(:)
        call locate(src)
        if (.not. is_struct(src, dt)) call error('cannot assign a value that is not of derived type to a '// &
                                                 dt_name(tr%dt)//' variable')
        if (dt /= tr%dt) call error('cannot assign a '//dt_name(dt)//' value to a '//dt_name(tr%dt)//' variable')
        if (nodes(src)%kind == N_CALL) then
            id = lookup(nodes(src)%name)
            if (syms(id)%is_type) then
                ! (ival = -9: the parent part of an extension's constructor.)
                if (dtypes(dt)%abstract .and. nodes(src)%ival /= -9) &
                    call error('an ABSTRACT type has no structure constructor')
                if (dtypes(dt)%parent /= 0) then
                    call assign_extended_constructor(tr, src, dt)
                    return
                end if
                ! A structure constructor: components by position or keyword.
                allocate (actual(dtypes(dt)%ncomp), cn(dtypes(dt)%ncomp))
                do c = 1, dtypes(dt)%ncomp
                    cn(c) = dtypes(dt)%comps(c)%name
                end do
                call match_args(src, cn, actual, constructor=.true.)
                do c = 1, dtypes(dt)%ncomp
                    sub = tr
                    sub%nlev = sub%nlev + 1
                    sub%path = tr%path//'%'//dtypes(dt)%comps(c)%name
                    sub%lev_rank(sub%nlev) = dtypes(dt)%comps(c)%rank
                    sub%lev_node(sub%nlev) = 0
                    sub%dt = dtypes(dt)%comps(c)%dt
                    sub%substring = 0
                    v = actual(c)
                    if (v == 0) then
                        ! The default value of each leaf of the component; an
                        ! omitted ALLOCATABLE component is unallocated.
                        do m = dtypes(dt)%comps(c)%leaf0, dtypes(dt)%comps(c)%leaf0 + dtypes(dt)%comps(c)%nleaf - 1
                            if (dtypes(dt)%leaves(m)%alloc .or. dtypes(dt)%leaves(m)%deferred .or. &
                                dtypes(dt)%leaves(m)%pointer) then
                                call clear_leaf(leaf_node(tr, m), dtypes(dt)%leaves(m))
                                cycle
                            end if
                            if (dtypes(dt)%leaves(m)%init_slot == 0) &
                                call error_at(src, 'component "'//dtypes(dt)%comps(c)%name//'" of '//dt_name(dt)// &
                                              ' has no default value, so the constructor must give it')
                            call emit_assignment(leaf_node(tr, m), constant_node(dtypes(dt)%leaves(m)))
                        end do
                    else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%pointer) then
                        ! A pointer component of a constructor is pointer-assigned.
                        call gen_ptr_assign(leaf_node(sub, 0), v)
                    else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%owned) then
                        call owned_from(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
                    else if (sub%dt == 0) then
                        call emit_assignment(leaf_node(sub, 0), v)
                    else
                        call assign_struct(sub, v)
                    end if
                end do
                return
            end if
            if (syms(id)%proc > 0) then
                ! A function result: copied into a hidden variable, then assigned.
                call struct_ref(src, sr)
                do m = 1, dtypes(dt)%nleaf
                    call assign_leaf(leaf_node(tr, m), leaf_node(sr, m), dtypes(dt)%leaves(m))
                end do
                return
            end if
        end if
        call resolve(src, sr, found)
        do m = 1, dtypes(dt)%nleaf
            call assign_leaf(leaf_node(tr, m), leaf_node(sr, m), dtypes(dt)%leaves(m))
        end do
    end subroutine assign_struct

    ! t(...) for an extended type t: the components in order are those of the
    ! parent type (given by position or keyword, or all at once by the
    ! parent's name as a keyword) and then t's own; this assigns the parent
    ! component from a constructor of the parent and the rest as usual.
    recursive subroutine assign_extended_constructor(tr, src, dt)
        type(sref_t), intent(in) :: tr
        integer, intent(in) :: src, dt
        integer :: pdt, np, i, a, npos, pc_node, own, whole
        type(sref_t) :: sub
        character(:), allocatable :: pname
        pdt = dtypes(dt)%parent
        pname = dtypes(dt)%comps(1)%name
        np = ctor_count(pdt)
        pc_node = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
        nodes(pc_node)%name = dtypes(pdt)%name
        nodes(pc_node)%ival = -9
        own = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
        nodes(own)%name = nodes(src)%name
        whole = 0
        npos = 0
        do i = 1, nkids(src)
            a = kid(src, i)
            if (nodes(a)%kind == N_KWARG) then
                if (nodes(a)%name == pname) then
                    whole = nodes(a)%a
                else if (in_ctor(pdt, nodes(a)%name)) then
                    call add_kid(pc_node, a)
                else
                    call add_kid(own, a)
                end if
            else
                npos = npos + 1
                if (npos <= np) then
                    call add_kid(pc_node, a)
                else
                    call add_kid(own, a)
                end if
            end if
        end do
        if (whole /= 0 .and. nkids(pc_node) > 0) &
            call error_at(src, 'the parent component "'//pname//'" is given both whole and by its components')
        sub = tr
        sub%nlev = sub%nlev + 1
        sub%path = tr%path//'%'//pname
        sub%lev_rank(sub%nlev) = 0
        sub%lev_node(sub%nlev) = 0
        sub%dt = pdt
        sub%substring = 0
        if (whole /= 0) then
            call assign_struct(sub, whole)
        else
            if (lookup(dtypes(pdt)%name) == 0) call error_at(src, 'type "'//dtypes(pdt)%name//'" is not visible here')
            call assign_struct(sub, pc_node)
        end if
        ! The own components: a constructor of t without the parent's.
        call own_components(tr, own, dt)
    contains
        logical function in_ctor(t, name)
            integer, intent(in) :: t
            character(*), intent(in) :: name
            in_ctor = component_path_len(t, name) > 0 .or. name == dtypes(t)%name
        end function in_ctor
    end subroutine assign_extended_constructor

    ! The number of components in the constructor order of type t.
    recursive integer function ctor_count(t) result(n)
        integer, intent(in) :: t
        integer :: c
        ! (The placeholder of a type without components is not one.)
        n = 0
        do c = 1, dtypes(t)%ncomp
            if (dtypes(t)%comps(c)%name /= '$empty') n = n + 1
        end do
        if (dtypes(t)%parent /= 0) n = n - 1 + ctor_count(dtypes(t)%parent)
    end function ctor_count

    ! The components of t other than its parent component, from the
    ! arguments of constructor node own (by position from the first own one).
    recursive subroutine own_components(tr, own, dt)
        type(sref_t), intent(in) :: tr
        integer, intent(in) :: own, dt
        integer :: c, m, v, no
        integer, allocatable :: actual(:)
        character(len=63), allocatable :: cn(:)
        type(sref_t) :: sub
        no = dtypes(dt)%ncomp - 1
        allocate (actual(max(no, 1)), cn(max(no, 1)))
        actual = 0
        do c = 2, dtypes(dt)%ncomp
            cn(c - 1) = dtypes(dt)%comps(c)%name
        end do
        if (no > 0) call match_args(own, cn(1:no), actual(1:no), constructor=.true.)
        if (no == 0 .and. nkids(own) > 0) call error_at(own, 'too many arguments to type('//dtypes(dt)%name//')')
        do c = 2, dtypes(dt)%ncomp
            sub = tr
            sub%nlev = sub%nlev + 1
            sub%path = tr%path//'%'//dtypes(dt)%comps(c)%name
            sub%lev_rank(sub%nlev) = dtypes(dt)%comps(c)%rank
            sub%lev_node(sub%nlev) = 0
            sub%dt = dtypes(dt)%comps(c)%dt
            sub%substring = 0
            v = actual(c - 1)
            if (v == 0) then
                do m = dtypes(dt)%comps(c)%leaf0, dtypes(dt)%comps(c)%leaf0 + dtypes(dt)%comps(c)%nleaf - 1
                    if (dtypes(dt)%leaves(m)%alloc .or. dtypes(dt)%leaves(m)%deferred .or. &
                        dtypes(dt)%leaves(m)%pointer) then
                        call clear_leaf(leaf_node(tr, m), dtypes(dt)%leaves(m))
                        cycle
                    end if
                    if (dtypes(dt)%leaves(m)%init_slot == 0) &
                        call error_at(own, 'component "'//dtypes(dt)%comps(c)%name//'" of '//dt_name(dt)// &
                                      ' has no default value, so the constructor must give it')
                    call emit_assignment(leaf_node(tr, m), constant_node(dtypes(dt)%leaves(m)))
                end do
            else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%pointer) then
                call gen_ptr_assign(leaf_node(sub, 0), v)
            else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%owned) then
                call owned_from(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
            else if (sub%dt == 0) then
                call emit_assignment(leaf_node(sub, 0), v)
            else
                call assign_struct(sub, v)
            end if
        end do
    end subroutine own_components

    ! An ALLOCATABLE component (handle t) given by value v in a constructor:
    ! a new object of v's type (a copy of v's object, if polymorphic).
    recursive subroutine owned_from(t, v, lf)
        integer, intent(in) :: t, v
        type(leaf_t), intent(in) :: lf
        integer :: hv, vdt, hid
        if (lf%is_any) then
            call any_store(t, v)
            return
        end if
        hv = dt_handle(v, vdt)
        if (hv /= 0) then
            call copy_owned(t, hv, vdt)
            return
        end if
        if (.not. is_struct(v, vdt)) call error_at(v, 'this component needs a value of '//dt_name(lf%ptr_dt))
        if (.not. extends_type(vdt, lf%ptr_dt)) call error_at(v, dt_name(vdt)//' does not extend '//dt_name(lf%ptr_dt))
        if (vdt /= lf%ptr_dt .and. .not. lf%is_class) &
            call error_at(v, 'this component needs a value of '//dt_name(lf%ptr_dt))
        hid = hidden_handle()
        call new_object(hid, vdt)
        call emit_assignment(heap_element(vdt, name_node_of(hid)), v)
        call emit_assignment(t, name_node_of(hid))
    end subroutine owned_from

    ! Assign one leaf of a structure. An ALLOCATABLE component takes the
    ! allocation status of the source (and a deferred-length one its length).
    recursive subroutine assign_leaf(t, v, lf)
        integer, intent(in) :: t, v
        type(leaf_t), intent(in) :: lf
        integer :: pc, it, iv
        if (lf%owned .and. lf%is_any .and. .not. raw_any) then
            ! A CLASS(*) ALLOCATABLE component: a copy of the value.
            call any_store(t, v)
            return
        end if
        if (lf%owned) then
            ! An ALLOCATABLE component of derived type: a copy of its object.
            call copy_owned(t, v, lf%ptr_dt)
            return
        end if
        if ((lf%alloc .or. lf%deferred .or. lf%pointer) .and. nodes(t)%kind == N_NAME .and. nodes(v)%kind == N_NAME) then
            it = lookup(nodes(t)%name)
            iv = lookup(nodes(v)%name)
            call locate(t)
            call check_not_intent_in(it)
            if (lf%pointer) then
                ! Assigning a structure copies the association of a pointer.
                pc = emit(OP_PASSOC, syms(it)%arr, syms(iv)%arr, 0, 0, 0, at_line, at_col)
            else if (lf%alloc) then
                pc = emit(OP_ASSIGN_ALLOC, syms(it)%arr, syms(iv)%arr, 0, 0, 0, at_line, at_col)
            else
                pc = emit(OP_MOVX, syms(it)%slot, syms(iv)%slot, BANK_CHAR, 0, 0, at_line, at_col)
            end if
            return
        end if
        call emit_assignment(t, v)
    end subroutine assign_leaf

    ! An omitted ALLOCATABLE component of a constructor: unallocated, or for
    ! deferred-length CHARACTER undefined.
    subroutine clear_leaf(t, lf)
        integer, intent(in) :: t
        type(leaf_t), intent(in) :: lf
        integer :: pc, it
        it = lookup(nodes(t)%name)
        if (it == 0 .or. nodes(t)%kind /= N_NAME) call error_at(t, 'internal error: unexpected component reference')
        if (lf%pointer) then
            pc = emit(OP_PNULLIFY, 0, syms(it)%arr, 0, 0, 0, at_line, at_col)
        else if (lf%alloc) then
            pc = emit(OP_AFREE, 0, syms(it)%arr, 0, 0, 0, at_line, at_col)
        else
            pc = emit(OP_UNDEF, 0, syms(it)%slot, BANK_CHAR, 0, 0, at_line, at_col)
        end if
    end subroutine clear_leaf

    ! A reference to the default value of leaf lf, as a hidden named constant.
    function constant_node(lf) result(e)
        type(leaf_t), intent(in) :: lf
        integer :: e, id
        nhidden = nhidden + 1
        id = add_symbol('$c'//int_str(int(nhidden, i8)), lf%ty, lf%init_slot, .true.)
        e = new_node(N_NAME, at_line, at_col)
        nodes(e)%name = syms(id)%name
    end function constant_node

    ! A leaf of a scalar component of array variable id, to stand for it in
    ! SIZE, LBOUND, UBOUND, SHAPE and ALLOCATED.
    integer function proxy_leaf(id) result(lid)
        integer, intent(in) :: id
        integer :: m, dt
        dt = syms(id)%dt
        do m = 1, dtypes(dt)%nleaf
            if (dtypes(dt)%leaves(m)%rank == 0) then
                lid = lookup(syms(id)%name//'%'//dtypes(dt)%leaves(m)%path)
                return
            end if
        end do
        lid = 0
        call error('inquiries about an array of a type whose components are all arrays are not supported yet')
    end function proxy_leaf

    ! PRINT or READ of a structure: its leaves, in order.
    ! A whole array of derived type as an I/O item: its elements in array
    ! element order, as the implied DO ((a(i, j), i = ...), j = ...).
    recursive subroutine struct_array_items(n, reading)
        integer, intent(in) :: n
        logical, intent(in) :: reading
        integer :: id, r, dm, inner, imp, el, v, b, t
        integer :: idx(MAX_RANK)
        id = lookup(nodes(n)%name)
        r = syms(id)%rank
        el = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(el)%name = nodes(n)%name
        do dm = 1, r
            nhidden = nhidden + 1
            idx(dm) = add_symbol('$k'//int_str(int(nhidden, i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
            v = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(v)%name = syms(idx(dm))%name
            call add_kid(el, v)
        end do
        inner = el
        do dm = 1, r
            imp = new_node(N_IMPLIED_DO, nodes(n)%line, nodes(n)%col)
            v = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(v)%name = syms(idx(dm))%name
            nodes(imp)%a = v
            nodes(imp)%b = bound_call('lbound', dm)
            nodes(imp)%c = bound_call('ubound', dm)
            call add_kid(imp, inner)
            inner = imp
        end do
        t = TY_NONE
        call gen_implied_do(inner, merge(3, 1, reading), 0, t, .false.)
    contains
        integer function bound_call(fn, d) result(c)
            character(*), intent(in) :: fn
            integer, intent(in) :: d
            c = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(c)%name = fn
            b = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(b)%name = nodes(n)%name
            call add_kid(c, b)
            b = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(b)%name = int_str(int(d, i8))
            nodes(b)%ival = d
            call add_kid(c, b)
        end function bound_call
    end subroutine struct_array_items

    recursive subroutine struct_items(n, reading)
        integer, intent(in) :: n
        logical, intent(in) :: reading
        type(sref_t) :: sr
        integer :: m, e
        if (reading) then
            call struct_ref_var(n, sr)
        else
            call struct_ref(n, sr)
        end if
        if (struct_rank(sr) > 0) then
            if (nodes(n)%kind /= N_NAME) call error_at(n, 'a section of an array of derived type cannot be an '// &
                                                       'input or output item yet; use its elements in a DO loop')
            call struct_array_items(n, reading)
            return
        end if
        do m = 1, dtypes(sr%dt)%nleaf
            if (dtypes(sr%dt)%leaves(m)%alloc .or. dtypes(sr%dt)%leaves(m)%deferred) &
                call error_at(n, 'a structure with ALLOCATABLE components cannot be an input or output item; '// &
                              'use its components')
            if (dtypes(sr%dt)%leaves(m)%pointer .or. dtypes(sr%dt)%leaves(m)%ptr_dt > 0) &
                call error_at(n, 'a structure with POINTER or ALLOCATABLE components cannot be an input or '// &
                              'output item; use its components')
        end do
        call struct_items_ref(sr, reading)
        if (m < 0 .or. e < 0) continue
    end subroutine struct_items

    ! The components of structure sr in order; a component that is an array
    ! of structures is taken element by element, as Fortran requires.
    recursive subroutine struct_items_ref(sr, reading)
        type(sref_t), intent(in) :: sr
        logical, intent(in) :: reading
        type(sref_t) :: sub
        integer :: c, dt, cdt, crank, e, dm, args, x, total, k
        integer(i8) :: pos(MAX_RANK)
        dt = sr%dt
        do c = 1, dtypes(dt)%ncomp
            cdt = dtypes(dt)%comps(c)%dt
            crank = dtypes(dt)%comps(c)%rank
            sub = sr
            sub%nlev = sr%nlev + 1
            sub%path = sr%path//'%'//dtypes(dt)%comps(c)%name
            sub%lev_rank(sub%nlev) = crank
            sub%lev_node(sub%nlev) = 0
            sub%dt = cdt
            sub%substring = 0
            if (cdt == 0) then
                e = leaf_node(sub, 0)
                if (reading) then
                    call read_target(e)
                else
                    call print_one(e)
                end if
            else if (crank == 0) then
                call struct_items_ref(sub, reading)
            else
                total = int(product(dtypes(dt)%comps(c)%ext(1:crank)))
                if (total > 10000) call error('this structure has too many elements to be an input or output item')
                pos = 0
                do k = 1, total
                    args = new_node(N_ARGLIST, at_line, at_col)
                    do dm = 1, crank
                        x = int_node(dtypes(dt)%comps(c)%lo(dm) + pos(dm))
                        call add_kid(args, x)
                    end do
                    sub%lev_node(sub%nlev) = args
                    call struct_items_ref(sub, reading)
                    do dm = 1, crank
                        pos(dm) = pos(dm) + 1
                        if (pos(dm) < dtypes(dt)%comps(c)%ext(dm)) exit
                        pos(dm) = 0
                    end do
                end do
            end if
        end do
    end subroutine struct_items_ref

    ! A node with the INTEGER constant v.
    integer function int_node(v) result(e)
        integer(i8), intent(in) :: v
        integer :: lit
        lit = new_node(N_INT, at_line, at_col)
        nodes(lit)%name = int_str(abs(v))
        e = lit
        if (v < 0) then
            e = new_node(N_UNARY, at_line, at_col)
            nodes(e)%op = OP_NEG
            nodes(e)%a = lit
        end if
    end function int_node

    ! A structure that is a variable (for READ and INTENT(OUT) arguments).
    recursive subroutine struct_ref_var(n, sr)
        integer, intent(in) :: n
        type(sref_t), intent(out) :: sr
        logical :: found
        call resolve(n, sr, found)
        if (.not. found .or. sr%dt == 0) call error_at(n, 'a variable of derived type is required here')
    end subroutine struct_ref_var

    ! The preparation table covers every node, including those made while compiling.
    subroutine grow_prep()
        integer, allocatable :: t1(:), t2(:), t3(:), t4(:)
        integer :: n
        n = size(prep_loop)
        if (n >= size(nodes)) return
        allocate (t1(size(nodes)), t2(size(nodes)), t3(size(nodes)), t4(size(nodes)))
        t1 = 0
        t2 = 0
        t3 = 0
        t4 = 0
        t1(1:n) = prep_loop
        t2(1:n) = prep_kind
        t3(1:n) = prep_slot
        t4(1:n) = prep_ty
        call move_alloc(t1, prep_loop)
        call move_alloc(t2, prep_kind)
        call move_alloc(t3, prep_slot)
        call move_alloc(t4, prep_ty)
    end subroutine grow_prep

    ! Node t (N_CALL) is a substring of a CHARACTER scalar, as in s(i:j).
    logical function is_char_scalar(t)
        integer, intent(in) :: t
        integer :: id
        is_char_scalar = .false.
        id = lookup(nodes(t)%name)
        if (id == 0) return
        if (syms(id)%proc > 0 .or. syms(id)%rank > 0) return
        is_char_scalar = syms(id)%ty == TY_STR
    end function is_char_scalar

    ! Store CHARACTER value v into designator t: a scalar variable, a
    ! substring s(i:j), an array element a(k) or a substring a(k)(i:j).
    recursive subroutine store_char(t, v, record)
        integer, intent(in) :: t
        type(val_t), intent(in) :: v
        ! The record of an internal WRITE, which must fit.
        logical, intent(in), optional :: record
        integer :: id, pc, idx, lo, hi, base, mode
        type(val_t) :: e
        if (v%ty /= TY_STR) call error('cannot assign a '//type_name(v%ty)//' value to a CHARACTER variable')
        base = t
        if (nodes(t)%kind == N_SUBSTR) base = nodes(t)%a
        id = lookup(nodes(base)%name)
        if (nodes(base)%kind == N_NAME) id = variable(nodes(base)%name)
        if (id == 0) call error('"'//nodes(base)%name//'" is not declared')
        if (syms(id)%ty /= TY_STR .or. syms(id)%proc > 0) &
            call error('"'//nodes(base)%name//'" is not a CHARACTER variable')
        if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//syms(id)%name//'"')
        call check_not_intent_in(id)
        select case (nodes(t)%kind)
        case (N_NAME)
            if (syms(id)%rank > 0) call error('cannot assign a scalar here to the whole array "'//syms(id)%name//'"')
            mode = merge(0, 1, syms(id)%cdeferred)
            if (present(record) .and. mode == 1) mode = 2
            pc = emit(OP_CSET, syms(id)%slot, v%slot, mode, 0, 0, at_line, at_col)
        case (N_CALL)
            if (syms(id)%rank == 0) then
                call substring_range(t, lo, hi)
                pc = emit(OP_CSETSUB, syms(id)%slot, v%slot, lo, hi, 0, at_line, at_col)
            else
                if (rank_of(t) > 0) call error('cannot assign a scalar to an array section here')
                idx = gen_index(t, id)
                pc = emit(OP_ASTORE, 0, syms(id)%arr, idx, v%slot, 0, at_line, at_col)
            end if
        case default
            ! a(k)(i:j): read the element (defined or not), change it, store it.
            if (syms(id)%rank == 0) call error('"'//syms(id)%name//'" is not an array')
            if (rank_of(base) > 0) call error('substrings of array sections are not supported yet')
            idx = gen_index(base, id)
            e = temp(TY_STR)
            pc = emit(OP_ALOADX, e%slot, syms(id)%arr, idx, 0, 0, at_line, at_col)
            call substring_range_node(nodes(t)%b, lo, hi)
            pc = emit(OP_CSETSUB, e%slot, v%slot, lo, hi, 0, at_line, at_col)
            pc = emit(OP_ASTORE, 0, syms(id)%arr, idx, e%slot, 0, at_line, at_col)
        end select
    end subroutine store_char

    ! The range of substring reference t = s(i:j): slots of i and j (0 when absent).
    recursive subroutine substring_range(t, lo, hi)
        integer, intent(in) :: t
        integer, intent(out) :: lo, hi
        if (nkids(t) /= 1) call error_at(t, 'a substring has the form s(i:j)')
        call substring_range_node(kid(t, 1), lo, hi)
    end subroutine substring_range

    recursive subroutine substring_range_node(r, lo, hi)
        integer, intent(in) :: r
        integer, intent(out) :: lo, hi
        if (nodes(r)%kind /= N_RANGE) call error_at(r, 'a substring has the form s(i:j)')
        if (nodes(r)%c /= 0) call error_at(r, 'a substring cannot have a stride')
        lo = optional_subscript(nodes(r)%a)
        hi = optional_subscript(nodes(r)%b)
    end subroutine substring_range_node

    ! Inside a pure procedure (every function, and PURE subroutines).
    logical function in_pure()
        in_pure = .false.
        if (cur_proc > 0) in_pure = procs(cur_proc)%pure
    end function in_pure

    function unit_name() result(s)
        character(:), allocatable :: s
        if (procs(cur_proc)%is_sub) then
            s = 'pure subroutine "'//procs(cur_proc)%name//'"'
        else
            s = 'pure function "'//procs(cur_proc)%name//'"'
        end if
    end function unit_name

    ! CALL of subroutine pid. INTENT(IN) arguments are passed as for
    ! functions. An INTENT(OUT) or INTENT(INOUT) argument must be a variable:
    ! a scalar is copied in (INOUT) and back out, with whether it is defined;
    ! a whole array shares its storage; an array section is copied into a
    ! temporary and back.
    recursive subroutine gen_sub_call(s, pid)
        integer, intent(in) :: s, pid
        integer :: nd, i, j, k, id, pc, t, mark
        integer, allocatable :: actual(:), how(:), target(:), idx(:)
        type(val_t), allocatable :: vals(:)
        type(subs_t), allocatable :: ss(:)
        character(len=63), allocatable :: dn(:)
        character(:), allocatable :: sname, dname
        logical :: in_only, goto_check
        goto_check = .false.
        call locate(s)
        sname = procs(pid)%name
        if (in_pure() .and. .not. procs(pid)%pure) &
            call error('"'//sname//'" is not pure, so '//unit_name()//' cannot call it')
        call check_external_interface(s, pid)
        nd = procs(pid)%nd
        allocate (actual(nd), how(nd), target(nd), idx(nd), vals(nd), ss(nd), dn(nd))
        mark = ncopyback
        call expand_actuals(s, pid, actual)
        how = 0
        target = 0
        idx = 0
        do i = 1, nd
            k = actual(i)
            dname = procs(pid)%dname(i)%s
            if (k == 0) then
                if (.not. procs(pid)%dopt(i)) &
                    call error_at(s, 'subroutine "'//sname//'" requires the argument "'//dname//'"')
                how(i) = -1
                cycle
            end if
            call locate(k)
            if (passes_optional(k, pid, i)) then
                how(i) = -2
                if (syms(lookup(nodes(k)%name))%ty /= procs(pid)%dty(i)) &
                    call error('argument "'//dname//'" of "'//sname//'" must be '//type_name(procs(pid)%dty(i))// &
                               ', not '//type_name(syms(lookup(nodes(k)%name))%ty))
                cycle
            end if
            if (procs(pid)%dalloc(i) .or. procs(pid)%dpointer(i)) then
                how(i) = 5
                target(i) = alloc_actual(k, pid, i, 'subroutine "'//sname//'"')
                vals(i) = val_t(target(i), procs(pid)%dty(i))
                cycle
            end if
            ! An argument without INTENT is passed in and out when the actual
            ! argument is a variable, and only in otherwise.
            in_only = procs(pid)%dintent(i) == INTENT_IN
            if (procs(pid)%dintent(i) == 0) in_only = .not. definable_actual(k)
            if (in_only) then
                if (procs(pid)%drank(i) == 0) then
                    if (rank_of(k) > 0) call error('argument "'//dname//'" of "'//sname//'" must be a scalar')
                    vals(i) = gen_expr(k)
                else if (procs(pid)%dshape(i) /= 0) then
                    if (rank_of(k) == 0) then
                        how(i) = 6
                        target(i) = element_start(k, idx(i))
                        vals(i) = val_t(target(i), syms(lookup(nodes(k)%name))%ty)
                    else
                        vals(i) = gen_array(k, TY_NONE)
                    end if
                else
                    if (rank_of(k) /= procs(pid)%drank(i)) &
                        call error('argument "'//dname//'" of "'//sname//'" must be an array of rank '// &
                                   int_str(int(procs(pid)%drank(i), i8)))
                    vals(i) = gen_array(k, TY_NONE)
                end if
            else
                ! A variable that the subroutine defines.
                if (nodes(k)%kind /= N_NAME .and. nodes(k)%kind /= N_CALL) call not_variable()
                id = lookup(nodes(k)%name)
                if (nodes(k)%kind == N_NAME) id = variable(nodes(k)%name)
                if (id == 0) call not_variable()
                if (syms(id)%proc > 0) call not_variable()
                if (nodes(k)%kind == N_CALL .and. syms(id)%rank == 0) call not_variable()
                if (syms(id)%is_param) call error('cannot pass PARAMETER "'//syms(id)%name// &
                                                  '" to argument "'//dname//'", which is INTENT('//intent_word(i)//')')
                if (syms(id)%intent_in) call error('cannot pass INTENT(IN) argument "'//syms(id)%name// &
                                                   '" to argument "'//dname//'", which is INTENT('//intent_word(i)//')')
                if (syms(id)%active_do) call error('cannot pass DO variable "'//syms(id)%name// &
                                                   '" to INTENT('//intent_word(i)//') argument "'//dname// &
                                                   '" inside its loop')
                call check_not_intent_in(id)
                if (procs(pid)%dshape(i) /= 0 .and. rank_of(k) == 0 .and. nodes(k)%kind == N_CALL) then
                    ! An array element: the dummy array starts there.
                    how(i) = 6
                    target(i) = element_start(k, idx(i))
                    vals(i)%ty = syms(id)%ty
                    vals(i)%slot = target(i)
                    goto_check = .true.
                else if (procs(pid)%dshape(i) /= 0 .and. rank_of(k) > 0) then
                    continue
                else if (rank_of(k) /= procs(pid)%drank(i)) then
                    if (procs(pid)%drank(i) == 0) call error('argument "'//dname//'" of "'//sname//'" must be a scalar')
                    call error('argument "'//dname//'" of "'//sname//'" must be an array of rank '// &
                               int_str(int(procs(pid)%drank(i), i8)))
                end if
                if (.not. goto_check) vals(i)%ty = syms(id)%ty
                if (goto_check) then
                    goto_check = .false.
                else if (procs(pid)%drank(i) == 0) then
                    if (nodes(k)%kind == N_NAME) then
                        how(i) = 1
                        target(i) = syms(id)%slot
                    else
                        how(i) = 2
                        target(i) = syms(id)%arr
                        idx(i) = gen_index(k, id)
                    end if
                else if (nodes(k)%kind == N_NAME) then
                    how(i) = 3
                    target(i) = syms(id)%arr
                else
                    how(i) = 4
                    target(i) = syms(id)%arr
                    ss(i) = eval_subscripts(k, id)
                    t = new_temp_array(rank_of(k), syms(id)%ty)
                    call locate(k)
                    call emit_section(target(i), ss(i))
                    pc = emit(OP_SEC_GETX, t, 0, 0, 0, 0, at_line, at_col)
                    vals(i)%slot = t
                end if
                ! A variable passed twice, once to be defined, would alias.
                if (nodes(k)%kind == N_NAME) then
                    do j = 1, nd
                        if (j == i .or. actual(j) == 0) cycle
                        if (nodes(actual(j))%kind == N_NAME .or. nodes(actual(j))%kind == N_CALL) then
                            if (nodes(actual(j))%name == nodes(k)%name) &
                                call error('"'//nodes(k)%name//'" is passed to "'//sname//'" twice, and argument "'// &
                                           dname//'" can change it')
                        end if
                    end do
                end if
            end if
            if (vals(i)%ty /= procs(pid)%dty(i)) &
                call error('argument "'//dname//'" of "'//sname//'" must be '//type_name(procs(pid)%dty(i))// &
                           ', not '//type_name(vals(i)%ty))
        end do
        call locate(s)
        do i = 1, nd
            if (how(i) >= 0) call pass_present(pid, i)
            select case (how(i))
            case (-1)
                call pass_absent(pid, i)
            case (-2)
                call pass_optional(pid, i, actual(i))
            case (0)
                if (procs(pid)%drank(i) == 0) then
                    pc = emit(mov_op(vals(i)%ty), procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                else
                    pc = emit(OP_BIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                end if
            case (1)
                ! A CHARACTER argument is always copied in, since it brings its length.
                if (procs(pid)%dintent(i) /= INTENT_OUT .or. vals(i)%ty == TY_STR .or. final_out(pid, i)) &
                    pc = emit(OP_MOVX, procs(pid)%xstore(i), target(i), bank_of(vals(i)%ty), 0, 0, at_line, at_col)
            case (2)
                if (procs(pid)%dintent(i) /= INTENT_OUT .or. vals(i)%ty == TY_STR .or. final_out(pid, i)) &
                    pc = emit(OP_ALOADX, procs(pid)%xstore(i), target(i), idx(i), 0, 0, at_line, at_col)
            case (3)
                pc = emit(OP_BIND, procs(pid)%xstore(i), target(i), 0, 0, 0, at_line, at_col)
            case (5)
                pc = emit(OP_AMOVE, procs(pid)%xstore(i), target(i), 0, 0, 0, at_line, at_col)
            case (6)
                pc = emit(OP_BIND_AT, procs(pid)%xstore(i), target(i), idx(i), 0, 0, at_line, at_col)
            case default
                pc = emit(OP_BIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
            end select
        end do
        call emit_call(s, pid, actual)
        call add_edge(cur_proc, pid)
        do i = 1, nd
            select case (how(i))
            case (1)
                pc = emit(OP_MOVX, target(i), procs(pid)%xstore(i), bank_of(vals(i)%ty), 0, 0, at_line, at_col)
            case (2)
                pc = emit(OP_ASTOREX, 0, target(i), idx(i), procs(pid)%xstore(i), 0, at_line, at_col)
            case (3)
                pc = emit(OP_UNBIND, procs(pid)%xstore(i), target(i), 0, 0, 0, at_line, at_col)
            case (4)
                pc = emit(OP_UNBIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                call emit_section(target(i), ss(i))
                pc = emit(OP_SEC_SETX, 0, vals(i)%slot, 0, 0, 0, at_line, at_col)
            case (5)
                pc = emit(OP_AMOVE, target(i), procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            case (6)
                pc = emit(OP_UNBIND_AT, procs(pid)%xstore(i), target(i), 0, 0, 0, at_line, at_col)
            end select
        end do
        call finish_copies(mark)
    contains
        subroutine not_variable()
            call error('argument "'//dname//'" of "'//sname//'" is INTENT('//intent_word(i)// &
                       '), so it must be a variable')
        end subroutine not_variable

        function intent_word(j) result(w)
            integer, intent(in) :: j
            character(:), allocatable :: w
            w = trim(merge('OUT  ', 'INOUT', procs(pid)%dintent(j) == INTENT_OUT))
        end function intent_word
    end subroutine gen_sub_call

    ! Variable id may be changed here: not an INTENT(IN) argument, not a
    ! module variable in a pure procedure, not a PROTECTED one outside its module.
    subroutine check_not_intent_in(id)
        integer, intent(in) :: id
        if (syms(id)%intent_in) call error('cannot assign to INTENT(IN) argument "'//syms(id)%name//'"')
        if (syms(id)%assoc_value) call error('cannot change associate name "'//syms(id)%name// &
                                             '": its selector is an expression or cannot be changed')
        if (syms(id)%is_protected) &
            call error('"'//syms(id)%name//'" is PROTECTED, so only its module can change it')
        if (syms(id)%is_global .and. in_pure()) &
            call error(unit_name()//' cannot change the module variable "'//syms(id)%name//'"')
        if (in_pure() .and. cur_proc > 0) then
            if (procs(cur_proc)%host >= 0 .and. syms(id)%scope /= procs(cur_proc)%body_scope .and. &
                .not. syms(id)%is_global) &
                call error(unit_name()//' cannot change "'//syms(id)%name//'", a variable of its host')
        end if
    end subroutine check_not_intent_in

    ! MOVE_ALLOC(FROM, TO): TO takes over the allocation of FROM, which becomes
    ! unallocated.
    subroutine gen_move_alloc(s)
        integer, intent(in) :: s
        integer :: actual(2), ids(2), j, pc
        character(len=4) :: dn(2)
        dn = ['from', 'to  ']
        call match_args(s, dn, actual)
        do j = 1, 2
            if (actual(j) == 0) call error_at(s, 'MOVE_ALLOC requires the '//upper(trim(dn(j)))//' argument')
            call locate(actual(j))
            ids(j) = 0
            if (nodes(actual(j))%kind == N_NAME) ids(j) = lookup(nodes(actual(j))%name)
            if (ids(j) == 0) call error('the '//upper(trim(dn(j)))//' argument of MOVE_ALLOC must be an '// &
                                        'ALLOCATABLE array')
            if (.not. syms(ids(j))%is_alloc .or. syms(ids(j))%rank == 0) &
                call error('the '//upper(trim(dn(j)))//' argument of MOVE_ALLOC must be an ALLOCATABLE array')
            call check_not_intent_in(ids(j))
        end do
        if (syms(ids(1))%ty /= syms(ids(2))%ty .or. syms(ids(1))%rank /= syms(ids(2))%rank) &
            call error_at(s, 'the arguments of MOVE_ALLOC must have the same type, kind and rank')
        call locate(s)
        pc = emit(OP_AMOVE, syms(ids(2))%arr, syms(ids(1))%arr, 0, 0, 0, at_line, at_col)
    end subroutine gen_move_alloc

    ! CALL of an intrinsic subroutine. Arguments are matched to dummy names by
    ! position or keyword; each present argument is a variable the call sets.
    recursive subroutine gen_call_stmt(s)
        integer, intent(in) :: s
        character(:), allocatable :: name
        integer :: i, j, n, arg, pos, pc
        integer :: actual(3)
        character(len=10) :: dummies(3)
        integer :: ndummy, nrequired
        name = nodes(s)%name
        if (name == 'move_alloc') then
            call gen_move_alloc(s)
            return
        end if
        select case (name)
        case ('random_number')
            dummies(1) = 'harvest'; ndummy = 1; nrequired = 1
        case ('cpu_time')
            dummies(1) = 'time'; ndummy = 1; nrequired = 1
        case ('random_seed')
            dummies(1) = 'size'; dummies(2) = 'put'; dummies(3) = 'get'
            ndummy = 3; nrequired = 0
        case ('system_clock')
            dummies(1) = 'count'; dummies(2) = 'count_rate'; dummies(3) = 'count_max'
            ndummy = 3; nrequired = 0
        case default
            call error('unknown subroutine "'//name//'" (user-defined subroutines are not supported yet)')
        end select

        actual = 0
        n = nkids(s)
        if (n > ndummy) call error('too many arguments to '//name)
        pos = 0
        do i = 1, n
            arg = kid(s, i)
            if (nodes(arg)%kind == N_KWARG) then
                j = findloc(dummies(1:ndummy), nodes(arg)%name, 1)
                if (j == 0) call error_at(arg, name//' has no argument named "'//nodes(arg)%name//'"')
                pos = -1
                if (actual(j) /= 0) call error_at(arg, 'argument '//upper(trim(dummies(j)))//' is given twice')
                actual(j) = nodes(arg)%a
            else
                if (pos < 0) call error_at(arg, 'a positional argument cannot follow a keyword argument')
                pos = pos + 1
                j = pos
                actual(j) = arg
            end if
        end do
        do i = 1, nrequired
            if (actual(i) == 0) call error(name//' requires the '//upper(trim(dummies(i)))//' argument')
        end do

        select case (name)
        case ('random_number')
            call set_by_call(actual(1), S_RANDOM_NUMBER, .true.)
        case ('cpu_time')
            call set_by_call(actual(1), S_CPU_TIME, .true.)
        case ('random_seed')
            if (any(actual /= 0)) call error('RANDOM_SEED arguments are not supported yet (they are arrays)')
            pc = emit(OP_CALL_INTRINSIC, 0, 0, 0, S_RANDOM_SEED, 0, at_line, at_col)
        case ('system_clock')
            if (actual(1) /= 0) call set_by_call(actual(1), S_CLOCK_COUNT, .false.)
            if (actual(2) /= 0) call set_by_call(actual(2), S_CLOCK_RATE, .false.)
            if (actual(3) /= 0) call set_by_call(actual(3), S_CLOCK_MAX, .false.)
        end select
    end subroutine gen_call_stmt

    ! Emit an intrinsic subroutine call that sets the variable named by node n.
    ! RANDOM_NUMBER also accepts an array, an element or a section.
    recursive subroutine set_by_call(n, which, want_real)
        integer, intent(in) :: n, which
        logical, intent(in) :: want_real
        integer :: id, pc, t, idx
        type(val_t) :: v
        type(loop_t) :: lp
        type(subs_t) :: ss
        call locate(n)
        if (nodes(n)%kind == N_CALL) then
            id = lookup(nodes(n)%name)
            if (id == 0) call error('this argument must be a variable')
            if (syms(id)%rank == 0) call error('this argument must be a variable')
        else if (nodes(n)%kind /= N_NAME) then
            call error('this argument must be a variable')
        end if
        id = variable(nodes(n)%name)
        if (syms(id)%rank > 0) then
            if (which /= S_RANDOM_NUMBER) call error('this argument must be a scalar')
            if (syms(id)%is_param) call error('cannot pass PARAMETER "'//syms(id)%name//'" as an argument that is set')
            if (.not. is_real(syms(id)%ty)) &
                call error('this argument must be REAL, not '//type_name(syms(id)%ty))
            call check_not_intent_in(id)
            v = temp(syms(id)%ty)
            if (nodes(n)%kind == N_NAME) then
                call loop_open(syms(id)%arr, 0, lp)
                pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, which, kind_of(v%ty), at_line, at_col)
                pc = emit(OP_ASTORE, 0, syms(id)%arr, cur_idx, v%slot, 0, at_line, at_col)
                call loop_close(lp)
            else if (rank_of(n) == 0) then
                pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, which, kind_of(v%ty), at_line, at_col)
                idx = gen_index(n, id)
                pc = emit(OP_ASTORE, 0, syms(id)%arr, idx, v%slot, 0, at_line, at_col)
            else
                ss = eval_subscripts(n, id)
                t = new_temp_array(rank_of(n), syms(id)%ty)
                call emit_section(syms(id)%arr, ss)
                pc = emit(OP_SEC_SHAPE, t, 0, 0, 0, 0, at_line, at_col)
                call loop_open(t, 0, lp)
                pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, which, kind_of(v%ty), at_line, at_col)
                pc = emit(OP_ASTORE, 0, t, cur_idx, v%slot, 0, at_line, at_col)
                call loop_close(lp)
                call emit_section(syms(id)%arr, ss)
                pc = emit(OP_SEC_SET, 0, t, 0, 0, 0, at_line, at_col)
            end if
            return
        end if
        if (syms(id)%is_param) call error('cannot pass PARAMETER "'//syms(id)%name//'" as an argument that is set')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('cannot pass DO variable "'//syms(id)%name// &
                                           '" as an argument that is set inside its loop')
        if (want_real) then
            if (syms(id)%ty /= TY_R4 .and. syms(id)%ty /= TY_R8) &
                call error('this argument must be a REAL variable, not '//type_name(syms(id)%ty))
        else
            if (syms(id)%ty /= TY_I4 .and. syms(id)%ty /= TY_I8) &
                call error('this argument must be an INTEGER variable, not '//type_name(syms(id)%ty))
        end if
        pc = emit(OP_CALL_INTRINSIC, syms(id)%slot, 0, 0, which, kind_of(syms(id)%ty), at_line, at_col)
    end subroutine set_by_call

    recursive function gen_condition(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        v = gen_expr(n)
        if (v%ty /= TY_L) call error_at(n, 'a LOGICAL condition is required, not '//type_name(v%ty))
    end function gen_condition

    recursive subroutine gen_if(s)
        integer, intent(in) :: s
        integer :: i, arm, jf, pc, nend
        integer :: ends(nkids(s))
        type(val_t) :: c
        nend = 0
        do i = 1, nkids(s)
            arm = kid(s, i)
            jf = 0
            if (nodes(arm)%a /= 0) then
                c = gen_condition(nodes(arm)%a)
                jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, nodes(arm)%line, nodes(arm)%col)
            end if
            call gen_block(arm)
            if (i < nkids(s)) then
                nend = nend + 1
                ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, nodes(arm)%line, nodes(arm)%col)
            end if
            if (jf /= 0) call patch_target(jf, prog%nc + 1)
        end do
        do i = 1, nend
            call patch_target(ends(i), prog%nc + 1)
        end do
        pc = 0
    end subroutine gen_if

    ! SELECT CASE: the selector is evaluated once, then every case value is
    ! tested (they are constants that do not overlap, so order does not
    ! matter); control goes to the matching block, else to CASE DEFAULT.
    recursive subroutine gen_select(s)
        integer, intent(in) :: s
        integer :: i, j, c, items, item, pc, ndefault, def_case, nc, njump, nend, kind_sel
        integer, allocatable :: jumps(:), jump_case(:), ends(:)
        type(val_t) :: sel, lo, hi, t
        ! Case values seen so far, for the overlap check.
        integer(i8), allocatable :: ilo(:), ihi(:)
        type(string_t), allocatable :: slo(:), shi(:)
        logical, allocatable :: has_lo(:), has_hi(:), lval(:)
        integer :: nseen, item_line, item_col
        call locate(s)
        if (rank_of(nodes(s)%a) > 0) call error_at(nodes(s)%a, 'the SELECT CASE expression must be a scalar')
        sel = gen_expr(nodes(s)%a)
        call locate(s)
        if (is_int(sel%ty)) then
            kind_sel = 1
            sel = convert(sel, TY_I8)
        else if (sel%ty == TY_STR) then
            kind_sel = 2
        else if (sel%ty == TY_L) then
            kind_sel = 3
        else
            call error_at(nodes(s)%a, 'SELECT CASE needs an INTEGER, CHARACTER or LOGICAL expression, not '// &
                          type_name(sel%ty))
        end if
        nc = nkids(s)
        allocate (jumps(64), jump_case(64), ends(nc))
        allocate (ilo(64), ihi(64), slo(64), shi(64), has_lo(64), has_hi(64), lval(64))
        njump = 0
        nseen = 0
        ndefault = 0
        def_case = 0
        do i = 1, nc
            c = kid(s, i)
            call locate(c)
            if (nodes(c)%ival == 1) then
                ndefault = ndefault + 1
                if (ndefault > 1) call error('CASE DEFAULT is given twice')
                def_case = i
                cycle
            end if
            items = nodes(c)%a
            do j = 1, nkids(items)
                item = kid(items, j)
                item_line = nodes(item)%line
                item_col = nodes(item)%col
                call add_seen()
                if (nodes(item)%kind == N_RANGE) then
                    if (kind_sel == 3) call error_at(item, 'a LOGICAL CASE value cannot be a range')
                    if (nodes(item)%a == 0 .and. nodes(item)%b == 0) call error_at(item, 'a CASE range needs a bound')
                    t = temp(TY_L)
                    if (nodes(item)%a /= 0 .and. nodes(item)%b /= 0) then
                        lo = case_value(nodes(item)%a, nseen, .true.)
                        hi = case_value(nodes(item)%b, nseen, .false.)
                        call compare(lo, sel, OP_LE, t)
                        pc = emit(OP_JMPF, 0, t%slot, 0, 0, 0, at_line, at_col)
                        call compare(sel, hi, OP_LE, t)
                        call jump_if_true(t, i)
                        call patch_target(pc, prog%nc + 1)
                    else if (nodes(item)%a /= 0) then
                        lo = case_value(nodes(item)%a, nseen, .true.)
                        call compare(lo, sel, OP_LE, t)
                        call jump_if_true(t, i)
                    else
                        hi = case_value(nodes(item)%b, nseen, .false.)
                        call compare(sel, hi, OP_LE, t)
                        call jump_if_true(t, i)
                    end if
                else
                    lo = case_value(item, nseen, .true.)
                    call copy_bound(nseen)
                    t = temp(TY_L)
                    if (kind_sel == 3) then
                        pc = emit(OP_LEQV, t%slot, sel%slot, lo%slot, 0, 0, at_line, at_col)
                    else
                        call compare(sel, lo, OP_EQ, t)
                    end if
                    call jump_if_true(t, i)
                end if
                call check_overlap(nseen)
            end do
        end do
        ! No case matched: the default block, or the end.
        njump = njump + 1
        if (njump > size(jumps)) call grow_jumps()
        jumps(njump) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        jump_case(njump) = def_case
        nend = 0
        do i = 1, nc
            c = kid(s, i)
            do j = 1, njump
                if (jump_case(j) == i) call patch_target(jumps(j), prog%nc + 1)
            end do
            call gen_block(c)
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        end do
        do j = 1, njump
            if (jump_case(j) == 0) call patch_target(jumps(j), prog%nc + 1)
        end do
        do j = 1, nend
            call patch_target(ends(j), prog%nc + 1)
        end do
    contains
        subroutine add_seen()
            nseen = nseen + 1
            if (nseen > size(ilo)) call grow_seen()
            has_lo(nseen) = .false.
            has_hi(nseen) = .false.
        end subroutine add_seen

        subroutine copy_bound(k)
            integer, intent(in) :: k
            has_hi(k) = has_lo(k)
            ihi(k) = ilo(k)
            shi(k) = slo(k)
        end subroutine copy_bound

        ! A constant case value of the selector's type; lower tells which
        ! bound of entry k of the seen list it is.
        recursive function case_value(e, k, lower) result(v)
            integer, intent(in) :: e, k
            logical, intent(in) :: lower
            type(val_t) :: v
            integer(i8) :: iv
            integer :: slot
            call locate(e)
            if (rank_of(e) > 0) call error('a CASE value must be a scalar')
            call check_case_type(e)
            select case (kind_sel)
            case (1)
                iv = const_int(e)
                v = constant_int(iv, TY_I8)
                if (lower) then
                    ilo(k) = iv
                    has_lo(k) = .true.
                else
                    ihi(k) = iv
                    has_hi(k) = .true.
                end if
            case (2)
                slot = const_value(e, TY_STR, '')
                v = val_t(slot, TY_STR)
                if (lower) then
                    slo(k)%s = prog%cinit(slot)%s
                    has_lo(k) = .true.
                else
                    shi(k)%s = prog%cinit(slot)%s
                    has_hi(k) = .true.
                end if
            case default
                slot = const_value(e, TY_L, '')
                v = val_t(slot, TY_L)
                lval(k) = prog%linit(slot)
                has_lo(k) = .true.
            end select
        end function case_value

        ! A case value must have the selector's type (any INTEGER kind).
        subroutine check_case_type(e)
            integer, intent(in) :: e
            integer :: saved, saved_loop
            logical :: saved_mode
            type(val_t) :: probe
            ! Check the type first, so the message names the problem.
            saved = prog%nc
            saved_mode = const_mode
            saved_loop = cur_loop
            const_mode = .true.
            cur_loop = 0
            probe = gen_expr(e)
            call truncate_code(saved)
            const_mode = saved_mode
            cur_loop = saved_loop
            call locate(e)
            select case (kind_sel)
            case (1); if (is_int(probe%ty)) return
            case (2); if (probe%ty == TY_STR) return
            case default; if (probe%ty == TY_L) return
            end select
            call error('a CASE value must have the type of the SELECT CASE expression ('// &
                       sel_type_name()//'), not '//type_name(probe%ty))
        end subroutine check_case_type

        function sel_type_name() result(w)
            character(:), allocatable :: w
            select case (kind_sel)
            case (1); w = 'INTEGER'
            case (2); w = 'CHARACTER'
            case default; w = 'LOGICAL'
            end select
        end function sel_type_name

        subroutine compare(x, y, op, r)
            type(val_t), intent(in) :: x, y
            integer, intent(in) :: op
            type(val_t), intent(in) :: r
            integer :: ipc
            if (kind_sel == 2) then
                ipc = emit(OP_CCMP, r%slot, x%slot, y%slot, op - OP_EQ + 1, 0, at_line, at_col)
            else
                ipc = emit(compare_op(op, .true.), r%slot, x%slot, y%slot, 0, 0, at_line, at_col)
            end if
        end subroutine compare

        subroutine jump_if_true(r, case_index)
            type(val_t), intent(in) :: r
            integer, intent(in) :: case_index
            njump = njump + 1
            if (njump > size(jumps)) call grow_jumps()
            jumps(njump) = emit(OP_JMPT, 0, r%slot, 0, 0, 0, at_line, at_col)
            jump_case(njump) = case_index
        end subroutine jump_if_true

        ! The value or range k must not overlap an earlier one.
        subroutine check_overlap(k)
            integer, intent(in) :: k
            integer :: m
            logical :: clash
            do m = 1, k - 1
                select case (kind_sel)
                case (1)
                    ! [lo, hi] with missing bounds unlimited; empty ranges match nothing.
                    if (has_lo(k) .and. has_hi(k)) then
                        if (ilo(k) > ihi(k)) return
                    end if
                    if (has_lo(m) .and. has_hi(m)) then
                        if (ilo(m) > ihi(m)) cycle
                    end if
                    clash = .true.
                    if (has_lo(k) .and. has_hi(m)) clash = clash .and. ilo(k) <= ihi(m)
                    if (has_lo(m) .and. has_hi(k)) clash = clash .and. ilo(m) <= ihi(k)
                case (2)
                    if (has_lo(k) .and. has_hi(k)) then
                        if (slo(k)%s > shi(k)%s) return
                    end if
                    if (has_lo(m) .and. has_hi(m)) then
                        if (slo(m)%s > shi(m)%s) cycle
                    end if
                    clash = .true.
                    if (has_lo(k) .and. has_hi(m)) clash = clash .and. slo(k)%s <= shi(m)%s
                    if (has_lo(m) .and. has_hi(k)) clash = clash .and. slo(m)%s <= shi(k)%s
                case default
                    clash = lval(k) .eqv. lval(m)
                end select
                if (clash) call die(item_line, item_col, 'this CASE value overlaps an earlier one', EXIT_SOURCE_ERROR)
            end do
        end subroutine check_overlap

        subroutine grow_jumps()
            integer, allocatable :: t1(:), t2(:)
            allocate (t1(2*size(jumps)), t2(2*size(jumps)))
            t1(1:size(jumps)) = jumps
            t2(1:size(jumps)) = jump_case
            call move_alloc(t1, jumps)
            call move_alloc(t2, jump_case)
        end subroutine grow_jumps

        subroutine grow_seen()
            integer(i8), allocatable :: a1(:), a2(:)
            type(string_t), allocatable :: b1(:), b2(:)
            logical, allocatable :: c1(:), c2(:), c3(:)
            integer :: m
            m = size(ilo)
            allocate (a1(2*m), a2(2*m), b1(2*m), b2(2*m), c1(2*m), c2(2*m), c3(2*m))
            a1(1:m) = ilo; a2(1:m) = ihi; b1(1:m) = slo; b2(1:m) = shi
            c1(1:m) = has_lo; c2(1:m) = has_hi; c3(1:m) = lval
            call move_alloc(a1, ilo); call move_alloc(a2, ihi)
            call move_alloc(b1, slo); call move_alloc(b2, shi)
            call move_alloc(c1, has_lo); call move_alloc(c2, has_hi); call move_alloc(c3, lval)
        end subroutine grow_seen
    end subroutine gen_select

    ! WHERE: each mask is evaluated once into a LOGICAL array when its block is
    ! reached; the block's assignments are then made only where the control
    ! mask (this mask and not any earlier one) is true.
    recursive subroutine gen_where(s)
        integer, intent(in) :: s
        integer :: i, j, arm, st, rem, cur, mk, r
        type(val_t) :: mv
        rem = 0
        r = 0
        do i = 1, nkids(s)
            arm = kid(s, i)
            call locate(arm)
            if (nodes(arm)%a /= 0) then
                if (rank_of(nodes(arm)%a) == 0) call error_at(nodes(arm)%a, 'a WHERE mask must be an array')
                if (r == 0) r = rank_of(nodes(arm)%a)
                if (rank_of(nodes(arm)%a) /= r) call error_at(nodes(arm)%a, 'the masks of a WHERE construct must conform')
                mv = gen_array(nodes(arm)%a, TY_NONE)
                call locate(arm)
                if (mv%ty /= TY_L) call error('a WHERE mask must be LOGICAL, not '//type_name(mv%ty))
                mk = mask_combine(0, mv%slot, .false., r)
                if (rem == 0) then
                    cur = mk
                else
                    cur = mask_combine(rem, mk, .false., r)
                end if
                if (i < nkids(s)) rem = mask_combine(rem, mk, .true., r)
            else
                cur = rem
            end if
            do j = 1, nkids(arm)
                st = kid(arm, j)
                call locate(st)
                if (nodes(st)%kind == N_WHERE) call error('nested WHERE constructs are not supported yet')
                if (nodes(st)%kind /= N_ASSIGN) call error('only assignments can appear in a WHERE construct')
                call masked_assign(st, cur, r)
            end do
        end do
    end subroutine gen_where

    ! A new LOGICAL array: rem .and. mk (rem = 0: just mk), with mk negated
    ! when negate is true.
    integer function mask_combine(rem, mk, negate, r) result(t)
        integer, intent(in) :: rem, mk, r
        logical, intent(in) :: negate
        integer :: pc, j
        type(loop_t) :: lp
        type(val_t) :: x, y, z, f
        if (rem /= 0) pc = emit(OP_CONFORM, 0, rem, mk, 0, 0, at_line, at_col)
        t = new_temp_array(r, TY_L)
        pc = emit(OP_SHAPE_LIKE, t, mk, 0, 0, 0, at_line, at_col)
        call loop_open(mk, 0, lp)
        y = temp(TY_L)
        pc = emit(OP_ALOAD, y%slot, mk, cur_idx, 0, 0, at_line, at_col)
        if (negate) then
            z = temp(TY_L)
            pc = emit(OP_LNOT, z%slot, y%slot, 0, 0, 0, at_line, at_col)
            y = z
        end if
        if (rem /= 0) then
            x = temp(TY_L)
            pc = emit(OP_ALOAD, x%slot, rem, cur_idx, 0, 0, at_line, at_col)
            z = temp(TY_L)
            f = logical_const(.false.)
            pc = emit(OP_MOVL, z%slot, f%slot, 0, 0, 0, at_line, at_col)
            j = emit(OP_JMPF, 0, x%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_MOVL, z%slot, y%slot, 0, 0, 0, at_line, at_col)
            call patch_target(j, prog%nc + 1)
            y = z
        end if
        pc = emit(OP_ASTORE, 0, t, cur_idx, y%slot, 0, at_line, at_col)
        call loop_close(lp)
    end function mask_combine

    ! target = rhs where mask (a LOGICAL array) is true.
    recursive subroutine masked_assign(st, mask, r)
        integer, intent(in) :: st, mask, r
        integer :: t, rhs, id, arr, lid, base, pc, j, i, saved_loop, saved_idx, tmp
        type(loop_t) :: lp
        type(val_t) :: m, v
        type(subs_t) :: ss
        logical :: section
        t = nodes(st)%a
        rhs = nodes(st)%b
        call locate(t)
        if (nodes(t)%kind /= N_NAME .and. nodes(t)%kind /= N_CALL) call error('a WHERE assignment must be to an array')
        id = lookup(nodes(t)%name)
        if (nodes(t)%kind == N_NAME) id = variable(nodes(t)%name)
        if (id == 0) call error('a WHERE assignment must be to an array')
        if (syms(id)%rank == 0 .or. syms(id)%proc > 0 .or. rank_of(t) == 0) &
            call error('a WHERE assignment must be to an array')
        if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//syms(id)%name//'"')
        call check_not_intent_in(id)
        if (rank_of(t) /= r) call error('the target of a WHERE assignment must conform to the mask')
        if (rank_of(rhs) > 0 .and. rank_of(rhs) /= r) call error('this array does not conform to the WHERE mask')
        section = nodes(t)%kind == N_CALL
        arr = syms(id)%arr
        if (section) then
            ss = eval_subscripts(t, id)
            tmp = new_temp_array(r, syms(id)%ty)
            call locate(t)
            call emit_section(arr, ss)
            pc = emit(OP_SEC_GETX, tmp, 0, 0, 0, 0, at_line, at_col)
            arr = tmp
        end if
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(rhs, lid)
        call locate(t)
        pc = emit(OP_CONFORM, 0, mask, arr, 0, 0, at_line, at_col)
        do i = base + 1, nleaves
            pc = emit(OP_CONFORM, 0, mask, leaves(i), 0, 0, at_line, at_col)
        end do
        call loop_open(mask, lid, lp)
        m = temp(TY_L)
        pc = emit(OP_ALOAD, m%slot, mask, cur_idx, 0, 0, at_line, at_col)
        j = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        v = gen_expr(rhs)
        call locate(t)
        call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
        v = convert(v, syms(id)%ty)
        pc = emit(OP_ASTORE, 0, arr, cur_idx, v%slot, 0, at_line, at_col)
        call patch_target(j, prog%nc + 1)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
        if (section) then
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_SETX, 0, arr, 0, 0, 0, at_line, at_col)
        end if
    end subroutine masked_assign

    subroutine push_construct(name, loop)
        character(*), intent(in) :: name
        logical, intent(in), optional :: loop
        if (depth == size(cstack)) call error('DO constructs are nested too deeply')
        depth = depth + 1
        cstack(depth)%name = name
        cstack(depth)%nexit = 0
        cstack(depth)%ncycle = 0
        cstack(depth)%loop = .true.
        if (present(loop)) cstack(depth)%loop = loop
    end subroutine push_construct

    subroutine pop_construct(cycle_target, exit_target)
        integer, intent(in) :: cycle_target, exit_target
        integer :: i
        do i = 1, cstack(depth)%ncycle
            call patch_target(cstack(depth)%cycles(i), cycle_target)
        end do
        do i = 1, cstack(depth)%nexit
            call patch_target(cstack(depth)%exits(i), exit_target)
        end do
        depth = depth - 1
    end subroutine pop_construct

    recursive subroutine gen_do(s)
        integer, intent(in) :: s
        integer :: id, k, pc, test, body, next, var
        type(val_t) :: start, finish, step, trips
        var = nodes(s)%a
        call locate(var)
        id = variable(nodes(var)%name)
        if (syms(id)%rank > 0) call error('the DO variable must be a scalar, not the array "'//syms(id)%name//'"')
        if (.not. is_int(syms(id)%ty)) call error('the DO variable must be INTEGER, not '//type_name(syms(id)%ty))
        if (syms(id)%is_param) call error('PARAMETER "'//syms(id)%name//'" cannot be a DO variable')
        if (syms(id)%intent_in) call error('INTENT(IN) argument "'//syms(id)%name//'" cannot be a DO variable')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('"'//syms(id)%name//'" is already the variable of an enclosing DO')
        k = kind_of(syms(id)%ty)
        start = numeric_operand(nodes(s)%b, 'DO start')
        start = convert(start, syms(id)%ty)
        finish = numeric_operand(nodes(s)%c, 'DO end')
        finish = convert(finish, syms(id)%ty)
        if (nodes(s)%d /= 0) then
            step = numeric_operand(nodes(s)%d, 'DO step')
            step = convert(step, syms(id)%ty)
        else
            step = constant_int(1_i8, syms(id)%ty)
        end if
        call locate(s)
        trips = temp(TY_I8)
        pc = emit(OP_DO_TRIP, trips%slot, start%slot, finish%slot, step%slot, k, at_line, at_col)
        pc = emit(OP_MOVI, syms(id)%slot, start%slot, 0, 0, 0, at_line, at_col)
        test = emit(OP_DO_TEST, 0, trips%slot, 0, 0, 0, at_line, at_col)
        body = prog%nc + 1
        call push_construct(nodes(s)%name)
        syms(id)%active_do = .true.
        call gen_block(s)
        syms(id)%active_do = .false.
        call locate(s)
        next = emit(OP_DO_NEXT, body, trips%slot, syms(id)%slot, step%slot, k, at_line, at_col)
        call patch_target(test, prog%nc + 1)
        call pop_construct(next, prog%nc + 1)
    end subroutine gen_do

    recursive function numeric_operand(n, what) result(v)
        integer, intent(in) :: n
        character(*), intent(in) :: what
        type(val_t) :: v
        v = gen_expr(n)
        if (.not. is_int(v%ty)) call error_at(n, 'the '//what//' expression must be INTEGER, not '//type_name(v%ty))
    end function numeric_operand

    recursive subroutine gen_loop(s)
        integer, intent(in) :: s
        integer :: top, jf, pc
        type(val_t) :: c
        top = prog%nc + 1
        jf = 0
        if (nodes(s)%kind == N_DO_WHILE) then
            c = gen_condition(nodes(s)%a)
            jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, nodes(s)%line, nodes(s)%col)
        end if
        call push_construct(nodes(s)%name)
        call gen_block(s)
        pc = emit(OP_JMP, 0, top, 0, 0, 0, nodes(s)%line, nodes(s)%col)
        if (jf /= 0) call patch_target(jf, prog%nc + 1)
        call pop_construct(top, prog%nc + 1)
    end subroutine gen_loop

    recursive subroutine gen_exit_cycle(s)
        integer, intent(in) :: s
        integer :: level, pc
        character(:), allocatable :: what
        what = merge('EXIT ', 'CYCLE', nodes(s)%kind == N_EXIT)
        level = depth
        if (nodes(s)%name /= '') then
            do while (level > 0)
                if (cstack(level)%name == nodes(s)%name) exit
                level = level - 1
            end do
            if (level == 0) call error('no enclosing construct is named "'//nodes(s)%name//'"')
            if (.not. cstack(level)%loop .and. nodes(s)%kind /= N_EXIT) &
                call error('CYCLE "'//nodes(s)%name//'" needs a DO construct of that name')
        else
            ! Unnamed EXIT and CYCLE belong to the innermost DO loop.
            do while (level > 0)
                if (cstack(level)%loop) exit
                level = level - 1
            end do
            if (level == 0) call error(trim(what)//' outside a DO loop')
        end if
        pc = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        if (nodes(s)%kind == N_EXIT) then
            if (cstack(level)%nexit == size(cstack(level)%exits)) call error('too many EXIT statements in one loop')
            cstack(level)%nexit = cstack(level)%nexit + 1
            cstack(level)%exits(cstack(level)%nexit) = pc
        else
            if (cstack(level)%ncycle == size(cstack(level)%cycles)) call error('too many CYCLE statements in one loop')
            cstack(level)%ncycle = cstack(level)%ncycle + 1
            cstack(level)%cycles(cstack(level)%ncycle) = pc
        end if
    end subroutine gen_exit_cycle

    ! Output items are evaluated and written one at a time, so implied-DO
    ! lists and arrays need no list of values.
    recursive subroutine gen_print(s)
        integer, intent(in) :: s
        integer :: pc, fid, at, fn, fslot, un, unit, bits, ios, msl
        integer(i8) :: u
        logical :: internal
        type(format_t) :: fmt
        type(val_t) :: fv, rv, uv
        character(:), allocatable :: msg
        fid = 0
        fslot = 0
        fn = nodes(s)%a
        if (fn /= 0) then
            if (nodes(fn)%kind == N_STR) then
                call parse_format(nodes(fn)%name, fmt, msg, at)
                if (len(msg) > 0) &
                    call die(nodes(fn)%line, nodes(fn)%col + at, 'invalid format: '//msg, EXIT_SOURCE_ERROR)
                fid = new_format(fmt)
            else
                if (rank_of(fn) > 0) call error_at(fn, 'a format must be a CHARACTER scalar')
                fv = gen_expr(fn)
                if (fv%ty /= TY_STR) call error_at(fn, 'a format must be * or CHARACTER, not '//type_name(fv%ty))
                fslot = fv%slot
            end if
        end if
        ! The unit: standard output, a unit number, or a CHARACTER variable.
        unit = 6
        bits = 0
        internal = .false.
        un = nodes(s)%b
        if (un /= 0) then
            internal = is_char_designator(un)
            if (internal) then
                bits = PB_INTERNAL
            else
                if (rank_of(un) > 0) call error_at(un, 'a unit must be an INTEGER scalar')
                if (is_const_scalar(un)) then
                    u = const_int(un)
                    call locate(un)
                    if (u == 5) call error('cannot write to unit 5, which is standard input')
                    unit = int(u)
                else
                    uv = gen_expr(un)
                    if (.not. is_int(uv%ty)) call error_at(un, 'a unit must be an INTEGER scalar')
                    unit = uv%slot
                    bits = PB_UNIT_SLOT
                end if
            end if
        end if
        ios = 0
        if (nodes(s)%c /= 0) ios = io_int_var(nodes(s)%c, 'IOSTAT')
        if (nodes(s)%branches /= 0 .and. ios == 0) ios = new_slot(BANK_INT, '', .false.)
        if (nodes(s)%d /= 0) then
            call locate(nodes(s)%d)
            if (fn == 0) call error('ADVANCE= needs an explicit format, not *')
            if (internal) call error('ADVANCE= is not allowed in an internal WRITE')
            select case (lower(trim(adjustl(const_text(nodes(s)%d, 'ADVANCE=')))))
            case ('no'); bits = ior(bits, PB_NO_ADVANCE)
            case ('yes')
            case default; call error('ADVANCE= must be "YES" or "NO"')
            end select
        end if
        if (nodes(s)%op /= 0) then
            msl = io_var(nodes(s)%op, 'IOMSG', 'a CHARACTER')
            call locate(s)
            pc = emit(OP_WRITE_OPTS, 0, msl, 0, 0, 0, at_line, at_col)
        end if
        call locate(s)
        pc = emit(OP_PRINT_BEGIN, ios, fid, fslot, bits, unit, at_line, at_col)
        call print_items(s)
        call locate(s)
        if (internal) then
            rv = temp(TY_STR)
            pc = emit(OP_PRINT_END, rv%slot, 0, 0, 0, 0, at_line, at_col)
            call locate(un)
            call store_char(un, rv, record=.true.)
        else
            pc = emit(OP_PRINT_END, 0, 0, 0, 0, 0, at_line, at_col)
        end if
        if (nodes(s)%branches /= 0) call gen_io_branches(s, ios, nodes(s)%c /= 0, .false.)
    end subroutine gen_print

    recursive subroutine gen_read(s)
        integer, intent(in) :: s
        integer :: pc, fid, at, fn, fslot, un, src, ios, usl, noadv, szl, msl
        integer(i8) :: u
        type(format_t) :: fmt
        type(val_t) :: fv, sv, uv
        character(:), allocatable :: msg
        usl = 0
        fid = 0
        fslot = 0
        fn = nodes(s)%a
        if (fn /= 0) then
            if (nodes(fn)%kind == N_STR) then
                call parse_format(nodes(fn)%name, fmt, msg, at)
                if (len(msg) > 0) &
                    call die(nodes(fn)%line, nodes(fn)%col + at, 'invalid format: '//msg, EXIT_SOURCE_ERROR)
                fid = new_format(fmt)
            else
                if (rank_of(fn) > 0) call error_at(fn, 'a format must be a CHARACTER scalar')
                fv = gen_expr(fn)
                if (fv%ty /= TY_STR) call error_at(fn, 'a format must be * or CHARACTER, not '//type_name(fv%ty))
                fslot = fv%slot
            end if
        end if
        ! The unit: standard input, or a CHARACTER value (an internal READ).
        src = 0
        un = nodes(s)%b
        if (un /= 0) then
            if (is_char_designator(un)) then
                if (rank_of(un) > 0) call error_at(un, 'an internal READ from a CHARACTER array is not supported yet')
                sv = gen_expr(un)
                src = sv%slot
            else
                if (rank_of(un) > 0) call error_at(un, 'a unit must be an INTEGER scalar')
                usl = 0
                if (is_const_scalar(un)) then
                    u = const_int(un)
                    call locate(un)
                    if (u == 6 .or. u == 0) call error('cannot read from unit '//int_str(u)//', which is for output')
                    if (u /= 5) then
                        uv = constant_int(u, TY_I8)
                        usl = uv%slot
                    end if
                else
                    uv = gen_expr(un)
                    if (.not. is_int(uv%ty)) call error_at(un, 'a unit must be an INTEGER scalar')
                    usl = uv%slot
                end if
            end if
        end if
        ios = 0
        if (nodes(s)%c /= 0) ios = io_int_var(nodes(s)%c, 'IOSTAT')
        ! Branch labels need the status, in a hidden variable without IOSTAT=.
        if (nodes(s)%branches /= 0 .and. ios == 0) ios = new_slot(BANK_INT, '', .false.)
        noadv = 0
        if (nodes(s)%d /= 0) then
            call locate(nodes(s)%d)
            if (fn == 0) call error('ADVANCE= needs an explicit format, not *')
            if (src /= 0) call error('ADVANCE= is not allowed in an internal READ')
            select case (lower(trim(adjustl(const_text(nodes(s)%d, 'ADVANCE=')))))
            case ('no'); noadv = 1
            case ('yes')
            case default; call error('ADVANCE= must be "YES" or "NO"')
            end select
        end if
        szl = 0
        if (nodes(s)%ival /= 0) then
            call locate(int(nodes(s)%ival))
            if (noadv == 0) call error('SIZE= needs ADVANCE="NO"')
            szl = io_int_var(int(nodes(s)%ival), 'SIZE')
        end if
        msl = 0
        if (nodes(s)%op /= 0) msl = io_var(nodes(s)%op, 'IOMSG', 'a CHARACTER')
        call locate(s)
        if (noadv == 1 .or. msl /= 0) pc = emit(OP_READ_OPTS, 0, noadv, szl, msl, 0, at_line, at_col)
        pc = emit(OP_READ_BEGIN, usl, fid, fslot, src, ios, at_line, at_col)
        call read_items(s)
        call locate(s)
        pc = emit(OP_READ_END, 0, 0, 0, 0, 0, at_line, at_col)
        if (nodes(s)%branches /= 0) call gen_io_branches(s, ios, nodes(s)%c /= 0, .true.)
    end subroutine gen_read

    ! A unit or similar value that is a constant: a literal or a named constant.
    recursive logical function is_const_scalar(n) result(yes)
        integer, intent(in) :: n
        integer :: id
        yes = .false.
        select case (nodes(n)%kind)
        case (N_INT)
            yes = .true.
        case (N_NAME)
            id = lookup(nodes(n)%name)
            if (id > 0) yes = syms(id)%is_param .and. syms(id)%rank == 0
        case (N_UNARY)
            yes = is_const_scalar(nodes(n)%a)
        end select
    end function is_const_scalar

    ! The value of a constant CHARACTER expression, for a specifier such as ADVANCE=.
    function const_text(n, what) result(text)
        integer, intent(in) :: n
        character(*), intent(in) :: what
        character(:), allocatable :: text
        integer :: sl
        if (rank_of(n) > 0) call error_at(n, what//' must be a CHARACTER scalar')
        sl = const_value(n, TY_STR, what)
        text = prog%cinit(sl)%s
    end function const_text

    ! The slot of the variable given to a specifier such as IOSTAT=.
    integer function io_int_var(n, what) result(slot)
        integer, intent(in) :: n
        character(*), intent(in) :: what
        slot = io_var(n, what, 'an INTEGER')
    end function io_int_var

    integer function io_var(n, what, kind_words) result(slot)
        integer, intent(in) :: n
        character(*), intent(in) :: what, kind_words
        integer :: id
        logical :: ok
        call locate(n)
        if (nodes(n)%kind == N_CALL .or. nodes(n)%kind == N_COMPONENT) &
            call error(what//'= into an array element or a component is not supported yet; use a scalar variable')
        if (nodes(n)%kind /= N_NAME) call error(what//'= needs '//kind_words//' variable')
        id = variable(nodes(n)%name)
        select case (kind_words)
        case ('an INTEGER'); ok = is_int(syms(id)%ty)
        case ('a LOGICAL'); ok = syms(id)%ty == TY_L
        case default; ok = syms(id)%ty == TY_STR
        end select
        if (syms(id)%rank > 0 .or. .not. ok .or. syms(id)%is_param .or. syms(id)%proc > 0) &
            call error(what//'= needs '//kind_words//' variable')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('cannot change DO variable "'//syms(id)%name//'" inside its loop')
        slot = syms(id)%slot
    end function io_var

    ! OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE or FLUSH: evaluate the
    ! specifiers, pass them with OP_IOSPEC, then run the statement.
    recursive subroutine gen_ioctl(s)
        integer, intent(in) :: s
        character(:), allocatable :: stmt, allowed, name, what
        integer :: i, k, e, spec, code, pc, id, nsp
        integer :: specs(IO_NSPEC), slots(IO_NSPEC), flags(IO_NSPEC)
        logical :: seen(IO_NSPEC)
        type(val_t) :: v
        stmt = nodes(s)%name
        what = upper(stmt)
        select case (stmt)
        case ('open')
            code = IOC_OPEN
            allowed = ' unit newunit file status action position form access iostat iomsg '
        case ('close')
            code = IOC_CLOSE
            allowed = ' unit status iostat iomsg '
        case ('inquire')
            code = IOC_INQUIRE
            allowed = ' unit file exist opened number name iostat iomsg '
        case ('rewind')
            code = IOC_REWIND
            allowed = ' unit iostat iomsg '
        case ('backspace')
            code = IOC_BACKSPACE
            allowed = ' unit iostat iomsg '
        case ('endfile')
            code = IOC_ENDFILE
            allowed = ' unit iostat iomsg '
        case default
            code = IOC_FLUSH
            allowed = ' unit iostat iomsg '
        end select
        seen = .false.
        nsp = 0
        do i = 1, nkids(s)
            k = kid(s, i)
            name = nodes(k)%name
            e = nodes(k)%a
            call locate(k)
            spec = 0
            select case (name)
            case ('unit'); spec = IO_UNIT
            case ('newunit'); spec = IO_NEWUNIT
            case ('file'); spec = IO_FILE
            case ('status'); spec = IO_STATUS
            case ('action'); spec = IO_ACTION
            case ('position'); spec = IO_POSITION
            case ('form'); spec = IO_FORM
            case ('access'); spec = IO_ACCESS
            case ('iostat'); spec = IO_IOSTAT
            case ('iomsg'); spec = IO_IOMSG
            case ('exist'); spec = IO_EXIST
            case ('opened'); spec = IO_OPENED
            case ('number'); spec = IO_NUMBER
            case ('name'); spec = IO_NAME
            case ('err')
                call error('ERR= needs a statement label, which is not supported; use IOSTAT= instead')
            end select
            if (spec == 0 .or. index(allowed, ' '//name//' ') == 0) &
                call error(upper(name)//'= is not supported in '//what//' yet')
            if (seen(spec)) call error(what//' has more than one '//upper(name)//'= specifier')
            seen(spec) = .true.
            nsp = nsp + 1
            specs(nsp) = spec
            flags(nsp) = 0
            select case (spec)
            case (IO_UNIT)
                if (rank_of(e) > 0) call error_at(e, 'a unit must be an INTEGER scalar')
                v = gen_expr(e)
                if (.not. is_int(v%ty)) call error_at(e, 'a unit must be an INTEGER scalar')
                slots(nsp) = v%slot
            case (IO_FILE, IO_STATUS, IO_ACTION, IO_POSITION, IO_FORM, IO_ACCESS)
                if (rank_of(e) > 0) call error_at(e, upper(name)//'= must be a CHARACTER scalar')
                v = gen_expr(e)
                if (v%ty /= TY_STR) call error_at(e, upper(name)//'= must be a CHARACTER scalar')
                slots(nsp) = v%slot
            case (IO_NEWUNIT, IO_IOSTAT, IO_NUMBER)
                slots(nsp) = io_int_var(e, upper(name))
            case (IO_EXIST, IO_OPENED)
                slots(nsp) = io_var(e, upper(name), 'a LOGICAL')
            case default
                slots(nsp) = io_var(e, upper(name), 'a CHARACTER')
                id = variable(nodes(e)%name)
                if (syms(id)%cdeferred) flags(nsp) = 1
            end select
        end do
        call locate(s)
        select case (code)
        case (IOC_OPEN)
            if (seen(IO_UNIT) .and. seen(IO_NEWUNIT)) call error('OPEN cannot have both UNIT= and NEWUNIT=')
            if (.not. (seen(IO_UNIT) .or. seen(IO_NEWUNIT))) call error('OPEN needs a unit or NEWUNIT=')
        case (IOC_INQUIRE)
            if (seen(IO_UNIT) .eqv. seen(IO_FILE)) call error('INQUIRE needs either a unit or FILE=')
        case default
            if (.not. seen(IO_UNIT)) call error(what//' needs a unit')
        end select
        do i = 1, nsp
            pc = emit(OP_IOSPEC, 0, specs(i), slots(i), flags(i), 0, at_line, at_col)
        end do
        pc = emit(OP_IOCTL, 0, code, 0, 0, 0, at_line, at_col)
    end subroutine gen_ioctl

    recursive subroutine read_items(parent)
        integer, intent(in) :: parent
        integer :: i, item, t
        do i = 1, nkids(parent)
            item = kid(parent, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                t = TY_NONE
                call gen_implied_do(item, 3, 0, t, .false.)
            else if (is_struct(item, t)) then
                call struct_items(item, .true.)
            else
                call read_target(item)
            end if
        end do
    end subroutine read_items

    ! Read one item into a variable, an array element, a whole array or a section.
    recursive subroutine read_target(n)
        integer, intent(in) :: n
        integer :: id, pc, idx, t
        type(val_t) :: v
        type(subs_t) :: ss
        call locate(n)
        if (nodes(n)%kind /= N_NAME .and. nodes(n)%kind /= N_CALL) then
            if (nodes(n)%kind == N_SUBSTR) call error('reading into a substring is not supported yet')
            call error('a READ item must be a variable')
        end if
        if (nodes(n)%kind == N_NAME) then
            id = variable(nodes(n)%name)
        else
            id = lookup(nodes(n)%name)
            if (id == 0) call error('a READ item must be a variable')
        end if
        if (syms(id)%proc > 0) call error('a READ item must be a variable, not the function "'//syms(id)%name//'"')
        if (syms(id)%is_param) call error('cannot read into PARAMETER "'//syms(id)%name//'"')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('cannot read into DO variable "'//syms(id)%name//'" inside its loop')
        if (nodes(n)%kind == N_NAME) then
            if (syms(id)%rank > 0) then
                pc = emit(OP_READ_ARRAY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
            else
                call emit_read(syms(id)%slot, syms(id)%ty, syms(id)%cdeferred)
            end if
            return
        end if
        if (syms(id)%rank == 0) then
            if (syms(id)%ty == TY_STR) call error('reading into a substring is not supported yet')
            call error('"'//syms(id)%name//'" is not an array')
        end if
        if (rank_of(n) == 0) then
            ! An element: read into a copy (which keeps its value for a null
            ! value), then store it back.
            idx = gen_index(n, id)
            v = temp(syms(id)%ty)
            pc = emit(OP_ALOADX, v%slot, syms(id)%arr, idx, 0, 0, at_line, at_col)
            call emit_read(v%slot, v%ty, .false.)
            pc = emit(OP_ASTOREX, 0, syms(id)%arr, idx, v%slot, 0, at_line, at_col)
        else
            ss = eval_subscripts(n, id)
            t = new_temp_array(rank_of(n), syms(id)%ty)
            call locate(n)
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_GETX, t, 0, 0, 0, 0, at_line, at_col)
            pc = emit(OP_READ_ARRAY, 0, t, 0, 0, 0, at_line, at_col)
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_SETX, 0, t, 0, 0, 0, at_line, at_col)
        end if
    end subroutine read_target

    subroutine emit_read(slot, ty, deferred)
        integer, intent(in) :: slot, ty
        logical, intent(in) :: deferred
        integer :: pc
        select case (ty)
        case (TY_I4, TY_I8); pc = emit(OP_READ_INT, slot, 0, 0, 0, kind_of(ty), at_line, at_col)
        case (TY_R4, TY_R8); pc = emit(OP_READ_REAL, slot, 0, 0, 0, kind_of(ty), at_line, at_col)
        case (TY_L); pc = emit(OP_READ_LOG, slot, 0, 0, 0, 0, at_line, at_col)
        case (TY_C4, TY_C8); pc = emit(OP_READ_COMPLEX, slot, 0, 0, 0, kind_of(ty), at_line, at_col)
        case default; pc = emit(OP_READ_CHAR, slot, 0, merge(0, 1, deferred), 0, 0, at_line, at_col)
        end select
    end subroutine emit_read

    ! Node n names a CHARACTER variable, element or substring (an internal file).
    logical function is_char_designator(n)
        integer, intent(in) :: n
        integer :: id, base
        is_char_designator = .false.
        base = n
        if (nodes(n)%kind == N_SUBSTR) base = nodes(n)%a
        if (nodes(base)%kind /= N_NAME .and. nodes(base)%kind /= N_CALL) return
        id = lookup(nodes(base)%name)
        if (id == 0) return
        if (syms(id)%proc > 0) return
        is_char_designator = syms(id)%ty == TY_STR
    end function is_char_designator

    recursive subroutine print_items(parent)
        integer, intent(in) :: parent
        integer :: i, item, t
        do i = 1, nkids(parent)
            item = kid(parent, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                t = TY_NONE
                call gen_implied_do(item, 1, 0, t, .false.)
            else if (is_struct(item, t)) then
                call struct_items(item, .false.)
            else
                call print_one(item)
            end if
        end do
    end subroutine print_items

    recursive subroutine print_one(item)
        integer, intent(in) :: item
        integer :: pc
        type(val_t) :: v
        do
            if (rank_of(item) > 0) then
                v = gen_array(item, TY_NONE)
                call locate(item)
                pc = emit(OP_PRINT_ARRAY, 0, v%slot, 0, 0, 0, at_line, at_col)
            else
                v = gen_expr(item)
                call locate(item)
                select case (v%ty)
                case (TY_I4, TY_I8)
                    pc = emit(OP_PRINT_INT, 0, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
                case (TY_R4, TY_R8)
                    pc = emit(OP_PRINT_REAL, 0, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
                case (TY_C4, TY_C8)
                    pc = emit(OP_PRINT_COMPLEX, 0, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
                case (TY_L)
                    pc = emit(OP_PRINT_LOGICAL, 0, v%slot, 0, 0, 0, at_line, at_col)
                case (TY_STR)
                    pc = emit(OP_PRINT_STR, 0, v%slot, 0, 0, 0, at_line, at_col)
                end select
            end if
            exit
        end do
    end subroutine print_one

    recursive subroutine gen_stop(s)
        integer, intent(in) :: s
        integer :: pc, how, a, d
        type(val_t) :: v
        d = int(nodes(s)%ival)
        how = 0
        a = 0
        if (nodes(s)%a /= 0) then
            v = gen_expr(nodes(s)%a)
            call locate(s)
            if (v%ty == TY_STR) then
                how = 2
            else if (is_int(v%ty)) then
                how = 1
            else
                call error('a STOP code must be INTEGER or CHARACTER, not '//type_name(v%ty))
            end if
            a = v%slot
        end if
        pc = emit(OP_STOP, d, a, 0, 0, how, at_line, at_col)
    end subroutine gen_stop

    ! ------------------------------------------------------------ expressions
    recursive function gen_expr(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        integer :: id, pc
        call locate(n)
        if (cur_loop /= 0 .and. n <= size(prep_loop)) then
            if (prep_loop(n) == cur_loop) then
                if (prep_kind(n) == 1) then
                    v = val_t(prep_slot(n), prep_ty(n))
                else
                    v = temp(prep_ty(n))
                    pc = emit(OP_ALOAD, v%slot, prep_slot(n), cur_idx, 0, 0, at_line, at_col)
                end if
                return
            end if
        end if
        select case (nodes(n)%kind)
        case (N_INT)
            v = int_literal(n)
        case (N_REAL)
            v = real_literal(n)
        case (N_CPLX)
            v = complex_literal(n)
        case (N_LOGIC)
            v%ty = TY_L
            v%slot = new_slot(BANK_LOGICAL, '', .true., lval=nodes(n)%ival == 1)
        case (N_STR)
            v%ty = TY_STR
            v%slot = new_slot(BANK_CHAR, '', .true., sval=nodes(n)%name)
        case (N_NAME)
            id = named(n)
            if (syms(id)%ty == TY_DT .and. syms(id)%proc == 0) &
                call error('the structure "'//syms(id)%name//'" cannot be used here; refer to one of its components')
            if (syms(id)%is_type) call error('"'//syms(id)%name//'" is a type, not a variable')
            if (syms(id)%proc > 0) then
                if (procs(syms(id)%proc)%is_sub) call error('"'//syms(id)%name//'" is a subroutine; call it with CALL')
                call error('"'//syms(id)%name//'" is a function; call it with arguments, as in '// &
                           syms(id)%name//'(...)')
            end if
            if (syms(id)%rank > 0) call error('the array "'//syms(id)%name//'" cannot be used here; a scalar is required')
            v = val_t(syms(id)%slot, syms(id)%ty)
        case (N_UNARY)
            v = gen_unary(n)
        case (N_BINARY)
            v = gen_binary(n)
        case (N_CALL)
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%is_type) call error('a structure constructor such as '//nodes(n)%name// &
                                                 '(...) can only be assigned, passed as an argument or printed')
                if (syms(id)%ty == TY_DT .and. syms(id)%proc == 0) &
                    call error('the structure "'//nodes(n)%name//'" cannot be used here; refer to one of its components')
                if (syms(id)%proc > 0) then
                    if (procs(syms(id)%proc)%rty == TY_DT) &
                        call error('the result of "'//nodes(n)%name//'" is a structure; it can only be assigned, '// &
                                   'passed as an argument or printed')
                    ! Inside an element loop an elemental function is called per element.
                    if (rank_of(n) > 0 .and. (cur_loop == 0 .or. .not. procs(syms(id)%proc)%elemental)) &
                        call error('the result of "'//nodes(n)%name// &
                                                   '" is an array; a scalar is required here')
                    v = gen_user_call(n, syms(id)%proc)
                    return
                end if
                if (syms(id)%rank == 0 .and. syms(id)%ty == TY_STR) then
                    v = gen_substring(n, named(n))
                    return
                end if
                if (syms(id)%rank > 0) then
                    if (rank_of(n) > 0) call error('an array section cannot be used here; a scalar is required')
                    v = gen_element(n, named(n))
                    return
                end if
            end if
            if (is_array_intrinsic(nodes(n)%name)) then
                if (rank_of(n) > 0) call error('the result of '//upper(nodes(n)%name)// &
                                               ' is an array; a scalar is required here')
                v = gen_array_intrinsic_scalar(n)
            else
                v = gen_call(n)
            end if
        case (N_SUBSTR)
            ! a(k)(i:j)
            id = lookup(nodes(nodes(n)%a)%name)
            if (id == 0) call error('"'//nodes(nodes(n)%a)%name//'" is not an array')
            if (syms(id)%rank == 0 .or. syms(id)%ty /= TY_STR) &
                call error('"'//nodes(nodes(n)%a)%name//'" is not a CHARACTER array')
            if (rank_of(nodes(n)%a) > 0) call error('substrings of array sections are not supported yet')
            v = gen_element(nodes(n)%a, named(nodes(n)%a))
            v = substring_of(v, nodes(n)%b)
        case (N_COMPONENT)
            call error('the structure component "'//nodes(n)%name//'" cannot be used here; refer to one of its components')
        case (N_ARRAY_CONS)
            call error('an array constructor cannot be used here; a scalar is required')
        case (N_IMPLIED_DO)
            call error('an implied-DO is only valid in an array constructor or an output list')
        case (N_RANGE)
            call error('a subscript triplet is only valid in an array subscript')
        case default
            call error('keyword arguments are only valid in an argument list')
        end select
    end function gen_expr

    ! s(i:j) for CHARACTER scalar id at node n.
    recursive function gen_substring(n, id) result(v)
        integer, intent(in) :: n, id
        type(val_t) :: v
        if (nkids(n) /= 1) call error_at(n, '"'//syms(id)%name//'" is a CHARACTER scalar; a substring has the form '// &
                                         syms(id)%name//'(i:j)')
        v = substring_of(val_t(syms(id)%slot, TY_STR), kid(n, 1))
    end function gen_substring

    recursive function substring_of(s, r) result(v)
        type(val_t), intent(in) :: s
        integer, intent(in) :: r
        type(val_t) :: v
        integer :: lo, hi, pc
        call substring_range_node(r, lo, hi)
        v = temp(TY_STR)
        pc = emit(OP_SUBSTR, v%slot, s%slot, lo, hi, 0, at_line, at_col)
    end function substring_of

    ! Symbol of the variable or named constant named by node n (N_NAME or
    ! N_CALL). In a constant expression only named constants and implied-DO
    ! variables of array constructors may appear.
    integer function named(n) result(id)
        integer, intent(in) :: n
        if (const_mode) then
            id = lookup(nodes(n)%name)
            if (id == 0) call error('"'//nodes(n)%name//'" is not a named constant')
            if (syms(id)%proc > 0) &
                call error('function "'//nodes(n)%name//'" cannot be used in a constant expression')
            if (.not. syms(id)%is_param .and. .not. syms(id)%is_implied) &
                call error('"'//nodes(n)%name//'" is a variable, not a named constant')
        else
            id = variable(nodes(n)%name)
        end if
    end function named

    function int_literal(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        character(:), allocatable :: text, digits, suffix
        integer :: u, i, k
        integer(i8) :: value, dig
        text = nodes(n)%name
        u = index(text, '_')
        if (u > 0) then
            digits = text(1:u - 1)
            suffix = text(u + 1:)
            k = literal_kind(suffix)
        else
            digits = text
            k = 4
        end if
        if (k /= 4 .and. k /= 8) call error('INTEGER kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
        value = 0
        do i = 1, len(digits)
            dig = iachar(digits(i:i)) - iachar('0')
            if (value > (huge(value) - dig)/10) call error('INTEGER literal '//digits//' is too large for any kind')
            value = value*10 + dig
        end do
        if (k == 4 .and. value > 2147483647_i8) &
            call error('INTEGER literal '//digits//' is too large for INTEGER(4); use an _8 kind suffix')
        v = constant_int(value, int_type(k))
    end function int_literal

    ! Kind from a literal suffix: digits or the name of an INTEGER PARAMETER.
    integer function literal_kind(suffix) result(k)
        character(*), intent(in) :: suffix
        integer :: id, ios
        if (verify(suffix, '0123456789') == 0) then
            read (suffix, *, iostat=ios) k
            return
        end if
        id = lookup(suffix)
        if (id == 0) call error('kind parameter "'//suffix//'" is not declared')
        if (.not. syms(id)%is_param .or. .not. is_int(syms(id)%ty)) &
            call error('kind "'//suffix//'" must be an INTEGER PARAMETER')
        k = int(prog%iinit(syms(id)%slot))
    end function literal_kind

    function real_literal(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        character(:), allocatable :: text
        integer :: u, k, i, ios
        real(sp) :: x4
        real(dp) :: x8
        text = nodes(n)%name
        k = 4
        u = index(text, '_')
        if (u > 0) then
            k = literal_kind(text(u + 1:))
            text = text(1:u - 1)
            if (index(text, 'd') > 0) call error('a REAL literal cannot have both a D exponent and a kind suffix')
        end if
        i = index(text, 'd')
        if (i > 0) then
            k = 8
            text(i:i) = 'e'
        end if
        if (k == 4) then
            read (text, *, iostat=ios) x4
            if (ios /= 0) call error('invalid REAL literal')
            v = constant_real(real(x4, dp), TY_R4)
        else if (k == 8) then
            read (text, *, iostat=ios) x8
            if (ios /= 0) call error('invalid REAL literal')
            v = constant_real(x8, TY_R8)
        else
            call error('REAL kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
        end if
    end function real_literal

    recursive function gen_unary(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        type(val_t) :: x
        integer :: pc
        x = gen_expr(nodes(n)%a)
        call locate(n)
        if (nodes(n)%op == OP_DEFINED) call error_at(n, 'operator '//nodes(n)%name//' is not defined; it '// &
                                                     'needs an INTERFACE OPERATOR('//nodes(n)%name//') block')
        select case (nodes(n)%op)
        case (OP_NOT)
            if (x%ty /= TY_L) call error('the operand of .NOT. must be LOGICAL, not '//type_name(x%ty))
            v = temp(TY_L)
            pc = emit(OP_LNOT, v%slot, x%slot, 0, 0, 0, at_line, at_col)
        case (OP_PLUS)
            if (.not. is_numeric(x%ty)) call error('the operand of unary + must be numeric, not '//type_name(x%ty))
            v = x
        case default
            if (.not. is_numeric(x%ty)) call error('the operand of unary - must be numeric, not '//type_name(x%ty))
            v = temp(x%ty)
            if (is_int(x%ty)) then
                pc = emit(OP_INEG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            else if (is_complex(x%ty)) then
                pc = emit(OP_ZNEG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            else
                pc = emit(OP_RNEG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            end if
        end select
    end function gen_unary

    function op_symbol(op) result(s)
        integer, intent(in) :: op
        character(:), allocatable :: s
        select case (op)
        case (OP_ADD); s = '+'
        case (OP_SUB); s = '-'
        case (OP_MUL); s = '*'
        case (OP_DIV); s = '/'
        case (OP_POW); s = '**'
        case (OP_EQ); s = '=='
        case (OP_NE); s = '/='
        case (OP_LT); s = '<'
        case (OP_LE); s = '<='
        case (OP_GT); s = '>'
        case (OP_GE); s = '>='
        case (OP_AND); s = '.AND.'
        case (OP_OR); s = '.OR.'
        case (OP_EQV); s = '.EQV.'
        case (OP_NEQV); s = '.NEQV.'
        case default; s = '//'
        end select
    end function op_symbol

    recursive function gen_binary(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        type(val_t) :: x, y
        integer :: op, pc, t, jump

        op = nodes(n)%op
        if (op == OP_DEFINED) call error_at(n, 'operator '//nodes(n)%name//' is not defined; it needs an '// &
                                            'INTERFACE OPERATOR('//nodes(n)%name//') block')
        if (op == OP_AND .or. op == OP_OR) then
            ! Short-circuit: the right operand is evaluated only when needed.
            x = gen_expr(nodes(n)%a)
            call locate(n)
            if (x%ty /= TY_L) call error('the operands of '//op_symbol(op)//' must be LOGICAL, not '//type_name(x%ty))
            v = temp(TY_L)
            pc = emit(OP_MOVL, v%slot, x%slot, 0, 0, 0, at_line, at_col)
            if (op == OP_AND) then
                jump = emit(OP_JMPF, 0, x%slot, 0, 0, 0, at_line, at_col)
            else
                jump = emit(OP_JMPT, 0, x%slot, 0, 0, 0, at_line, at_col)
            end if
            y = gen_expr(nodes(n)%b)
            call locate(n)
            if (y%ty /= TY_L) call error('the operands of '//op_symbol(op)//' must be LOGICAL, not '//type_name(y%ty))
            pc = emit(OP_MOVL, v%slot, y%slot, 0, 0, 0, at_line, at_col)
            call patch_target(jump, prog%nc + 1)
            return
        end if

        x = gen_expr(nodes(n)%a)
        y = gen_expr(nodes(n)%b)
        call locate(n)

        select case (op)
        case (OP_EQV, OP_NEQV)
            if (x%ty /= TY_L .or. y%ty /= TY_L) &
                call error('the operands of '//op_symbol(op)//' must be LOGICAL')
            v = temp(TY_L)
            pc = emit(merge(OP_LEQV, OP_LNEQV, op == OP_EQV), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
        case (OP_CONCAT)
            if (x%ty /= TY_STR .or. y%ty /= TY_STR) &
                call error('the operands of // must be CHARACTER, not '//type_name(x%ty)//' and '//type_name(y%ty))
            v = temp(TY_STR)
            pc = emit(OP_CCAT, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
        case (OP_EQ, OP_NE, OP_LT, OP_LE, OP_GT, OP_GE)
            if (x%ty == TY_L .and. y%ty == TY_L) &
                call error('LOGICAL values are compared with .EQV. or .NEQV., not '//op_symbol(op))
            if (x%ty == TY_STR .and. y%ty == TY_STR) then
                v = temp(TY_L)
                pc = emit(OP_CCMP, v%slot, x%slot, y%slot, op - OP_EQ + 1, 0, at_line, at_col)
                return
            end if
            if (.not. is_numeric(x%ty) .or. .not. is_numeric(y%ty)) &
                call error('cannot compare '//type_name(x%ty)//' with '//type_name(y%ty))
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(TY_L)
            if (is_complex(t)) then
                if (op /= OP_EQ .and. op /= OP_NE) &
                    call error('COMPLEX values cannot be compared with '//op_symbol(op)//'; only == and /= apply')
                pc = emit(merge(OP_ZEQ, OP_ZNE, op == OP_EQ), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
                return
            end if
            pc = emit(compare_op(op, is_int(t)), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
        case (OP_POW)
            v = gen_power(x, y)
        case default
            v = arith_vals(op, x, y)
        end select
    end function gen_binary

    ! (re, im): the parts are INTEGER or REAL; the kind is the larger REAL kind.
    recursive function complex_literal(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v, x, y
        integer :: k, pc
        if (.not. is_const_part(nodes(n)%a) .or. .not. is_const_part(nodes(n)%b)) &
            call error_at(n, 'the parts of a COMPLEX constant (re, im) must be constants; use CMPLX(x, y) '// &
                          'for other values')
        x = gen_expr(nodes(n)%a)
        y = gen_expr(nodes(n)%b)
        call locate(n)
        if (.not. (is_int(x%ty) .or. is_real(x%ty)) .or. .not. (is_int(y%ty) .or. is_real(y%ty))) &
            call error('the parts of a COMPLEX constant must be INTEGER or REAL')
        k = 4
        if (is_real(x%ty)) k = max(k, kind_of(x%ty))
        if (is_real(y%ty)) k = max(k, kind_of(y%ty))
        x = convert(x, real_type(k))
        y = convert(y, real_type(k))
        v = temp(complex_type(k))
        pc = emit(OP_ZCMPLX, v%slot, x%slot, y%slot, 0, k, at_line, at_col)
    end function complex_literal

    ! A literal or named constant, possibly signed.
    recursive logical function is_const_part(n) result(yes)
        integer, intent(in) :: n
        select case (nodes(n)%kind)
        case (N_REAL)
            yes = .true.
        case (N_UNARY)
            yes = nodes(n)%op /= OP_NOT .and. is_const_part(nodes(n)%a)
        case default
            yes = is_const_scalar(n)
        end select
    end function is_const_part

    ! x op y for numeric values and op one of + - * /.
    function arith_vals(op, x0, y0) result(v)
        integer, intent(in) :: op
        type(val_t), intent(in) :: x0, y0
        type(val_t) :: v, x, y
        integer :: t, pc
        if (.not. is_numeric(x0%ty) .or. .not. is_numeric(y0%ty)) &
            call error('the operands of '//op_symbol(op)//' must be numeric, not '// &
                       type_name(x0%ty)//' and '//type_name(y0%ty))
        t = common_type(x0%ty, y0%ty)
        x = convert(x0, t)
        y = convert(y0, t)
        v = temp(t)
        pc = emit(arith_code(op, t), v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
    end function arith_vals

    ! The instruction for x op y with operands of type t.
    integer function arith_code(op, t) result(code)
        integer, intent(in) :: op, t
        if (is_complex(t)) then
            select case (op)
            case (OP_ADD); code = OP_ZADD
            case (OP_SUB); code = OP_ZSUB
            case (OP_MUL); code = OP_ZMUL
            case default; code = OP_ZDIV
            end select
        else
            code = arith_op(op, is_int(t))
        end if
    end function arith_code

    integer function compare_op(op, int_operands) result(code)
        integer, intent(in) :: op
        logical, intent(in) :: int_operands
        select case (op)
        case (OP_EQ); code = OP_IEQ
        case (OP_NE); code = OP_INE
        case (OP_LT); code = OP_ILT
        case (OP_LE); code = OP_ILE
        case (OP_GT); code = OP_IGT
        case default; code = OP_IGE
        end select
        if (.not. int_operands) code = code - OP_ILT + OP_RLT
    end function compare_op

    integer function arith_op(op, int_operands) result(code)
        integer, intent(in) :: op
        logical, intent(in) :: int_operands
        select case (op)
        case (OP_ADD); code = merge(OP_IADD, OP_RADD, int_operands)
        case (OP_SUB); code = merge(OP_ISUB, OP_RSUB, int_operands)
        case (OP_MUL); code = merge(OP_IMUL, OP_RMUL, int_operands)
        case default; code = merge(OP_IDIV, OP_RDIV, int_operands)
        end select
    end function arith_op

    ! x ** y: INTEGER ** INTEGER stays INTEGER; REAL ** INTEGER uses repeated
    ! multiplication like compiled code; otherwise both become REAL.
    function gen_power(x0, y0) result(v)
        type(val_t), intent(in) :: x0, y0
        type(val_t) :: v, x, y
        integer :: pc, t
        x = x0
        y = y0
        if (.not. is_numeric(x%ty) .or. .not. is_numeric(y%ty)) &
            call error('the operands of ** must be numeric, not '//type_name(x%ty)//' and '//type_name(y%ty))
        if (is_int(x%ty) .and. is_int(y%ty)) then
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            v = temp(t)
            pc = emit(OP_IPOW, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
        else if (is_real(x%ty) .and. is_int(y%ty)) then
            v = temp(x%ty)
            pc = emit(OP_RPOWI, v%slot, x%slot, y%slot, kind_of(y%ty), kind_of(x%ty), at_line, at_col)
        else if (is_complex(x%ty) .and. is_int(y%ty)) then
            v = temp(x%ty)
            pc = emit(OP_ZPOWI, v%slot, x%slot, y%slot, kind_of(y%ty), kind_of(x%ty), at_line, at_col)
        else if (is_complex(x%ty) .or. is_complex(y%ty)) then
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            pc = emit(OP_ZPOW, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
        else
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            pc = emit(OP_RPOW, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
        end if
    end function gen_power

    ! ------------------------------------------------------------ arrays: classification
    logical function is_elemental(name)
        character(*), intent(in) :: name
        select case (name)
        case ('abs', 'sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'asin', 'acos', 'atan', 'atan2', &
              'sinh', 'cosh', 'tanh', 'aint', 'anint', 'mod', 'modulo', 'sign', 'dim', 'min', 'max', &
              'int', 'nint', 'floor', 'ceiling', 'real', 'dble', 'float', 'sngl', &
              'len_trim', 'adjustl', 'adjustr', 'index', 'scan', 'verify', 'achar', 'char', 'iachar', &
              'ichar', 'lge', 'lgt', 'lle', 'llt', 'merge', 'aimag', 'conjg', 'cmplx', 'dimag', 'dconjg', &
              'dcmplx')
            is_elemental = .true.
        case default
            is_elemental = .false.
        end select
    end function is_elemental

    logical function is_array_intrinsic(name)
        character(*), intent(in) :: name
        select case (name)
        case ('size', 'lbound', 'ubound', 'shape', 'allocated', 'sum', 'product', 'maxval', 'minval', &
              'count', 'any', 'all', 'dot_product', 'maxloc', 'minloc', 'matmul', 'transpose', 'reshape', &
              'pack', 'unpack', 'spread', 'cshift', 'eoshift', 'findloc')
            is_array_intrinsic = .true.
        case default
            is_array_intrinsic = .false.
        end select
    end function is_array_intrinsic

    ! Match the arguments of call n to the dummy names, by position or keyword.
    ! actual(i) is the expression node for dummies(i), or 0.
    subroutine match_args(n, dummies, actual, user, constructor)
        integer, intent(in) :: n
        character(*), intent(in) :: dummies(:)
        integer, intent(out) :: actual(:)
        logical, intent(in), optional :: user, constructor
        integer :: i, j, arg, pos
        character(:), allocatable :: fname
        fname = upper(nodes(n)%name)
        if (present(user)) fname = 'function "'//nodes(n)%name//'"'
        if (present(constructor)) fname = 'type('//nodes(n)%name//')'
        actual = 0
        pos = 0
        do i = 1, nkids(n)
            arg = kid(n, i)
            if (nodes(arg)%kind == N_KWARG) then
                j = findloc(dummies, nodes(arg)%name, 1)
                if (j == 0) then
                    if (present(constructor)) call error_at(arg, fname//' has no component "'//nodes(arg)%name//'"')
                    if (present(user)) call error_at(arg, fname//' has no argument named "'//nodes(arg)%name//'"')
                    call error_at(arg, fname//' has no argument named '//upper(nodes(arg)%name))
                end if
                if (actual(j) /= 0) call error_at(arg, 'argument '//upper(trim(dummies(j)))//' of '//fname// &
                                                  ' is given twice')
                actual(j) = nodes(arg)%a
                pos = -1
            else
                if (pos < 0) call error_at(arg, 'a positional argument cannot follow a keyword argument')
                pos = pos + 1
                if (pos > size(dummies)) call error_at(arg, 'too many arguments to '//fname)
                actual(pos) = arg
            end if
        end do
    end subroutine match_args

    ! Arguments of an array intrinsic, in the order of its dummy arguments.
    recursive subroutine array_args(n, actual)
        integer, intent(in) :: n
        integer, intent(out) :: actual(6)
        character(len=8) :: d(6)
        integer :: nd, nreq, i
        character(:), allocatable :: name
        name = nodes(n)%name
        d = ''
        select case (name)
        case ('size', 'lbound', 'ubound'); d(1:3) = [character(8) :: 'array', 'dim', 'kind']; nd = 3; nreq = 1
        case ('shape'); d(1:2) = [character(8) :: 'source', 'kind']; nd = 2; nreq = 1
        case ('allocated'); d(1) = 'array'; nd = 1; nreq = 1
        case ('sum', 'product', 'maxval', 'minval'); d(1:3) = [character(8) :: 'array', 'dim', 'mask']; nd = 3; nreq = 1
        case ('count'); d(1:3) = [character(8) :: 'mask', 'dim', 'kind']; nd = 3; nreq = 1
        case ('any', 'all'); d(1:2) = [character(8) :: 'mask', 'dim']; nd = 2; nreq = 1
        case ('dot_product'); d(1:2) = [character(8) :: 'vector_a', 'vector_b']; nd = 2; nreq = 2
        case ('maxloc', 'minloc'); d(1:5) = [character(8) :: 'array', 'dim', 'mask', 'kind', 'back']; nd = 5; nreq = 1
        case ('matmul'); d(1:2) = [character(8) :: 'matrix_a', 'matrix_b']; nd = 2; nreq = 2
        case ('transpose'); d(1) = 'matrix'; nd = 1; nreq = 1
        case ('pack'); d(1:3) = [character(8) :: 'array', 'mask', 'vector']; nd = 3; nreq = 2
        case ('unpack'); d(1:3) = [character(8) :: 'vector', 'mask', 'field']; nd = 3; nreq = 3
        case ('spread'); d(1:3) = [character(8) :: 'source', 'dim', 'ncopies']; nd = 3; nreq = 3
        case ('cshift'); d(1:3) = [character(8) :: 'array', 'shift', 'dim']; nd = 3; nreq = 2
        case ('eoshift'); d(1:4) = [character(8) :: 'array', 'shift', 'boundary', 'dim']; nd = 4; nreq = 2
        case ('findloc'); d = [character(8) :: 'array', 'value', 'dim', 'mask', 'kind', 'back']; nd = 6; nreq = 2
        case default; d(1:4) = [character(8) :: 'source', 'shape', 'pad', 'order']; nd = 4; nreq = 2
        end select
        actual = 0
        call match_args(n, d(1:nd), actual(1:nd))
        do i = 1, nreq
            if (actual(i) == 0) call error_at(n, upper(name)//' requires the '//upper(trim(d(i)))//' argument')
        end do
        ! The second positional argument of SUM, MAXLOC and the like is MASK
        ! when it is an array, and DIM otherwise.
        select case (name)
        case ('sum', 'product', 'maxval', 'minval', 'maxloc', 'minloc')
            if (actual(2) /= 0 .and. actual(3) == 0 .and. nkids(n) >= 2) then
                if (actual(2) == kid(n, 2)) then
                    if (rank_of(actual(2)) > 0) then
                        actual(3) = actual(2)
                        actual(2) = 0
                    end if
                end if
            end if
        case ('findloc')
            ! FINDLOC(array, value, mask) as well as FINDLOC(array, value, dim, mask).
            if (actual(3) /= 0 .and. actual(4) == 0 .and. nkids(n) >= 3) then
                if (actual(3) == kid(n, 3)) then
                    if (rank_of(actual(3)) > 0) then
                        actual(4) = actual(3)
                        actual(3) = 0
                    end if
                end if
            end if
        end select
    end subroutine array_args

    ! ------------------------------------------------------------ arrays: rank
    ! Rank of expression n, known at compile time; 0 for a scalar.
    recursive integer function rank_of(n) result(r)
        integer, intent(in) :: n
        integer :: id, i, k, rk
        r = 0
        if (n == 0) return
        select case (nodes(n)%kind)
        case (N_NAME)
            id = lookup(nodes(n)%name)
            if (id > 0) r = syms(id)%rank
        case (N_UNARY)
            r = rank_of(nodes(n)%a)
        case (N_BINARY)
            r = conform_rank(rank_of(nodes(n)%a), rank_of(nodes(n)%b), n)
        case (N_ARRAY_CONS)
            r = 1
        case (N_SUBSTR)
            r = rank_of(nodes(n)%a)
        case (N_CALL)
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%is_type) return
                if (syms(id)%proc > 0) then
                    r = user_call_rank(n, syms(id)%proc)
                    return
                end if
                if (syms(id)%rank == 0) return
                do i = 1, nkids(n)
                    k = kid(n, i)
                    if (nodes(k)%kind == N_RANGE) then
                        r = r + 1
                    else if (nodes(k)%kind /= N_KWARG) then
                        rk = rank_of(k)
                        if (rk > 1) call error_at(k, 'a vector subscript must be a rank-1 array')
                        r = r + rk
                    end if
                end do
            else
                r = intrinsic_rank(n)
            end if
        end select
    end function rank_of

    integer function conform_rank(r1, r2, n) result(r)
        integer, intent(in) :: r1, r2, n
        if (r1 > 0 .and. r2 > 0 .and. r1 /= r2) &
            call error_at(n, 'the operands are arrays of rank '//int_str(int(r1, i8))//' and '// &
                          int_str(int(r2, i8))//', which do not conform')
        r = max(r1, r2)
    end function conform_rank

    recursive integer function intrinsic_rank(n) result(r)
        integer, intent(in) :: n
        integer :: actual(6), i, k, ra, rb
        character(:), allocatable :: name
        name = nodes(n)%name
        r = 0
        if (is_elemental(name)) then
            do i = 1, nkids(n)
                k = kid(n, i)
                if (nodes(k)%kind == N_KWARG) then
                    if (nodes(k)%name == 'kind') cycle
                    k = nodes(k)%a
                end if
                r = conform_rank(r, rank_of(k), n)
            end do
            return
        end if
        if (.not. is_array_intrinsic(name)) return
        call array_args(n, actual)
        select case (name)
        case ('lbound', 'ubound')
            if (actual(2) == 0) r = 1
        case ('shape')
            r = 1
        case ('sum', 'product', 'maxval', 'minval', 'count', 'any', 'all')
            if (actual(2) /= 0) r = max(rank_of(actual(1)) - 1, 0)
        case ('maxloc', 'minloc')
            r = 1
            if (actual(2) /= 0) r = max(rank_of(actual(1)) - 1, 0)
        case ('matmul')
            ra = rank_of(actual(1))
            rb = rank_of(actual(2))
            if (ra < 1 .or. ra > 2 .or. rb < 1 .or. rb > 2 .or. (ra == 1 .and. rb == 1)) &
                call error_at(n, 'the arguments of MATMUL must be two matrices, or a matrix and a vector')
            r = ra + rb - 2
        case ('transpose')
            r = 2
        case ('reshape')
            r = static_size(actual(2))
        case ('pack')
            r = 1
        case ('unpack')
            r = rank_of(actual(2))
        case ('spread')
            r = rank_of(actual(1)) + 1
        case ('cshift', 'eoshift')
            r = rank_of(actual(1))
        case ('findloc')
            r = 1
            if (actual(3) /= 0) r = max(rank_of(actual(1)) - 1, 0)
        end select
    end function intrinsic_rank

    ! Number of elements of the SHAPE argument of RESHAPE, which must be
    ! known at compile time because it gives the rank of the result.
    recursive integer function static_size(n) result(r)
        integer, intent(in) :: n
        integer :: i, id, actual(6)
        r = -1
        select case (nodes(n)%kind)
        case (N_ARRAY_CONS)
            r = nkids(n)
            do i = 1, nkids(n)
                if (nodes(kid(n, i))%kind == N_IMPLIED_DO) r = -1
                if (nodes(kid(n, i))%kind /= N_IMPLIED_DO) then
                    if (rank_of(kid(n, i)) /= 0) r = -1
                end if
            end do
        case (N_CALL)
            if (nodes(n)%name == 'shape' .and. lookup(nodes(n)%name) == 0) then
                call array_args(n, actual)
                r = rank_of(actual(1))
            end if
        case (N_NAME)
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%rank == 1 .and. prog%arrays(syms(id)%arr)%is_static) &
                    r = int(prog%arrays(syms(id)%arr)%ext(1))
            end if
        end select
        if (r < 1 .or. r > MAX_RANK) &
            call error_at(n, 'the SHAPE argument of RESHAPE must have a size from 1 to 15 known at compile time')
    end function static_size

    ! An array-valued expression that is evaluated whole rather than element
    ! by element: a variable, section, constructor or transformational call.
    logical function is_leaf(n)
        integer, intent(in) :: n
        select case (nodes(n)%kind)
        case (N_NAME, N_ARRAY_CONS)
            is_leaf = .true.
        case (N_CALL)
            if (lookup(nodes(n)%name) > 0) then
                is_leaf = .true.
                if (syms(lookup(nodes(n)%name))%proc > 0) &
                    is_leaf = .not. procs(syms(lookup(nodes(n)%name))%proc)%elemental
            else
                is_leaf = .not. is_elemental(nodes(n)%name)
            end if
        case default
            is_leaf = .false.
        end select
    end function is_leaf

    ! ------------------------------------------------------------ arrays: element loops
    subroutine push_leaf(a)
        integer, intent(in) :: a
        integer, allocatable :: tmp(:)
        if (nleaves == size(leaves)) then
            allocate (tmp(2*size(leaves)))
            tmp(1:nleaves) = leaves(1:nleaves)
            call move_alloc(tmp, leaves)
        end if
        nleaves = nleaves + 1
        leaves(nleaves) = a
    end subroutine push_leaf

    subroutine record_prep(n, lid, what, v)
        integer, intent(in) :: n, lid, what
        type(val_t), intent(in) :: v
        call grow_prep()
        prep_loop(n) = lid
        prep_kind(n) = what
        prep_slot(n) = v%slot
        prep_ty(n) = v%ty
    end subroutine record_prep

    ! Evaluate, before element loop lid, everything in expression n that is
    ! not computed element by element.
    recursive subroutine prepare(n, lid)
        integer, intent(in) :: n, lid
        type(val_t) :: v
        integer :: i, k
        logical :: user
        if (rank_of(n) == 0) then
            v = gen_expr(n)
            call record_prep(n, lid, 1, v)
            return
        end if
        if (is_leaf(n)) then
            v = gen_leaf(n)
            call record_prep(n, lid, 2, v)
            call push_leaf(v%slot)
            return
        end if
        select case (nodes(n)%kind)
        case (N_UNARY)
            call prepare(nodes(n)%a, lid)
        case (N_BINARY)
            call prepare(nodes(n)%a, lid)
            call prepare(nodes(n)%b, lid)
        case (N_CALL)
            ! An elemental intrinsic (whose keyword arguments are kinds) or an
            ! elemental function (whose keyword arguments are values).
            user = lookup(nodes(n)%name) > 0
            do i = 1, nkids(n)
                k = kid(n, i)
                if (nodes(k)%kind /= N_KWARG) then
                    call prepare(k, lid)
                else if (user .or. nodes(k)%name /= 'kind') then
                    call prepare(nodes(k)%a, lid)
                end if
            end do
        end select
    end subroutine prepare

    ! Check at run time that the leaves above base all have one shape.
    subroutine emit_conforms(base)
        integer, intent(in) :: base
        integer :: i, pc
        do i = base + 2, nleaves
            if (leaves(i) /= leaves(base + 1)) &
                pc = emit(OP_CONFORM, 0, leaves(base + 1), leaves(i), 0, 0, at_line, at_col)
        end do
    end subroutine emit_conforms

    integer function new_temp_array(rank, ty) result(t)
        integer, intent(in) :: rank, ty
        t = new_array('', rank)
        if (ty /= TY_NONE) call set_array_type(t, ty)
    end function new_temp_array

    subroutine set_array_type(t, ty)
        integer, intent(in) :: t, ty
        prog%arrays(t)%bank = bank_of(ty)
        prog%arrays(t)%kind = kind_of(ty)
    end subroutine set_array_type

    ! Start a loop over the elements of array src. Nodes prepared for loop lid
    ! become visible to gen_expr; cur_idx is the 0-based element index.
    subroutine loop_open(src, lid, lp)
        integer, intent(in) :: src, lid
        type(loop_t), intent(out) :: lp
        lp%idx = new_slot(BANK_INT, '', .false.)
        lp%cnt = new_slot(BANK_INT, '', .false.)
        lp%init = emit(OP_ALOOP_INIT, lp%idx, src, lp%cnt, 0, 0, at_line, at_col)
        lp%body = prog%nc + 1
        lp%saved_loop = cur_loop
        lp%saved_idx = cur_idx
        cur_loop = lid
        cur_idx = lp%idx
    end subroutine loop_open

    subroutine loop_close(lp)
        type(loop_t), intent(in) :: lp
        integer :: pc
        pc = emit(OP_ALOOP_NEXT, lp%body, lp%idx, lp%cnt, 0, 0, at_line, at_col)
        call patch_target(lp%init, prog%nc + 1)
        cur_loop = lp%saved_loop
        cur_idx = lp%saved_idx
    end subroutine loop_close

    integer function mov_op(ty)
        integer, intent(in) :: ty
        select case (bank_of(ty))
        case (BANK_INT); mov_op = OP_MOVI
        case (BANK_REAL); mov_op = OP_MOVR
        case (BANK_COMPLEX); mov_op = OP_MOVZ
        case (BANK_CHAR); mov_op = OP_CMOV
        case default; mov_op = OP_MOVL
        end select
    end function mov_op

    function logical_const(value) result(v)
        logical, intent(in) :: value
        type(val_t) :: v
        v%ty = TY_L
        v%slot = new_slot(BANK_LOGICAL, '', .true., lval=value)
    end function logical_const

    subroutine check_assignable(vty, ty, name)
        integer, intent(in) :: vty, ty
        character(*), intent(in) :: name
        if ((ty == TY_STR) .neqv. (vty == TY_STR)) &
            call error('cannot assign a '//type_name(vty)//' value to '//type_name(ty)//' "'//name//'"')
        if ((ty == TY_L) .neqv. (vty == TY_L)) &
            call error('cannot assign a '//type_name(vty)//' value to '//type_name(ty)//' "'//name//'"')
    end subroutine check_assignable

    ! ------------------------------------------------------------ arrays: values
    ! Evaluate array expression n into an array (a variable's own storage when
    ! n is a whole variable) and return its number in slot. A wanted type other
    ! than TY_NONE converts the elements.
    recursive function gen_array(n, want) result(av)
        integer, intent(in) :: n, want
        type(val_t) :: av
        integer :: saved_loop, saved_idx
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        if (rank_of(n) == 0) call error_at(n, 'internal error: scalar where an array was expected')
        if (is_leaf(n)) then
            av = gen_leaf(n)
        else
            av = gen_elemental(n)
        end if
        call locate(n)
        if (want /= TY_NONE .and. av%ty /= want) av = convert_array(av, want)
        cur_loop = saved_loop
        cur_idx = saved_idx
    end function gen_array

    recursive function gen_leaf(n) result(av)
        integer, intent(in) :: n
        type(val_t) :: av
        integer :: id
        select case (nodes(n)%kind)
        case (N_NAME)
            id = named(n)
            av = val_t(syms(id)%arr, syms(id)%ty)
        case (N_ARRAY_CONS)
            av = gen_constructor(n)
        case default
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%proc > 0) then
                    av = gen_user_call(n, syms(id)%proc)
                else
                    av = gen_section_value(n, named(n))
                end if
            else
                if (.not. is_array_intrinsic(nodes(n)%name)) &
                    call error_at(n, 'unknown function "'//nodes(n)%name//'"')
                av = gen_array_intrinsic_array(n)
            end if
        end select
    end function gen_leaf

    ! An elemental expression, computed element by element into a temporary.
    recursive function gen_elemental(n) result(av)
        integer, intent(in) :: n
        type(val_t) :: av
        integer :: lid, base, t, pc, first
        type(loop_t) :: lp
        type(val_t) :: v
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(n, lid)
        call locate(n)
        if (nleaves == base) call error('internal error: array expression without array operands')
        call emit_conforms(base)
        first = leaves(base + 1)
        t = new_temp_array(rank_of(n), TY_NONE)
        pc = emit(OP_SHAPE_LIKE, t, first, 0, 0, 0, at_line, at_col)
        call loop_open(first, lid, lp)
        v = gen_expr(n)
        call locate(n)
        pc = emit(OP_ASTORE, 0, t, cur_idx, v%slot, 0, at_line, at_col)
        call loop_close(lp)
        call set_array_type(t, v%ty)
        nleaves = base
        av = val_t(t, v%ty)
    end function gen_elemental

    recursive function convert_array(av, want) result(r)
        type(val_t), intent(in) :: av
        integer, intent(in) :: want
        type(val_t) :: r, x, y
        integer :: t, pc
        type(loop_t) :: lp
        if ((av%ty == TY_L) .neqv. (want == TY_L)) &
            call error('cannot convert a '//type_name(av%ty)//' array to '//type_name(want))
        t = new_temp_array(prog%arrays(av%slot)%rank, want)
        pc = emit(OP_SHAPE_LIKE, t, av%slot, 0, 0, 0, at_line, at_col)
        call loop_open(av%slot, 0, lp)
        x = temp(av%ty)
        pc = emit(OP_ALOAD, x%slot, av%slot, cur_idx, 0, 0, at_line, at_col)
        y = convert(x, want)
        pc = emit(OP_ASTORE, 0, t, cur_idx, y%slot, 0, at_line, at_col)
        call loop_close(lp)
        r = val_t(t, want)
    end function convert_array

    ! ------------------------------------------------------------ arrays: assignment
    ! Assign expression rhs to the whole array arr. A scalar is broadcast. An
    ! allocatable array takes the shape of an array value, allocating or
    ! reallocating as needed.
    recursive subroutine assign_whole_array(arr, ty, rank, is_alloc, rhs, name)
        integer, intent(in) :: arr, ty, rank, rhs
        logical, intent(in) :: is_alloc
        character(*), intent(in) :: name
        integer :: r, pc, lid, base, first, saved_loop, saved_idx
        type(val_t) :: v
        type(loop_t) :: lp
        r = rank_of(rhs)
        call locate(rhs)
        if (r == 0) then
            v = gen_expr(rhs)
            call locate(rhs)
            call check_assignable(v%ty, ty, name)
            v = convert(v, ty)
            pc = emit(OP_AFILL, 0, arr, v%slot, 0, 0, at_line, at_col)
            return
        end if
        if (r /= rank) call error('cannot assign an array of rank '//int_str(int(r, i8))//' to "'//name// &
                                  '", which has rank '//int_str(int(rank, i8)))
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(rhs, lid)
        call locate(rhs)
        call emit_conforms(base)
        first = leaves(base + 1)
        if (is_alloc) then
            pc = emit(OP_REALLOC_LIKE, arr, first, 0, 0, merge(1, 0, nodes(rhs)%kind == N_NAME), at_line, at_col)
        else if (first /= arr) then
            pc = emit(OP_CONFORM, 0, arr, first, 0, 0, at_line, at_col)
        end if
        call loop_open(first, lid, lp)
        v = gen_expr(rhs)
        call locate(rhs)
        call check_assignable(v%ty, ty, name)
        v = convert(v, ty)
        pc = emit(OP_ASTORE, 0, arr, cur_idx, v%slot, 0, at_line, at_col)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
    end subroutine assign_whole_array

    recursive subroutine store_element(t, id, rhs)
        integer, intent(in) :: t, id, rhs
        integer :: idx, pc
        type(val_t) :: v
        if (rank_of(rhs) > 0) call error('cannot assign an array to an element of "'//syms(id)%name//'"')
        v = gen_expr(rhs)
        call locate(t)
        call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
        v = convert(v, syms(id)%ty)
        idx = gen_index(t, id)
        pc = emit(OP_ASTORE, 0, syms(id)%arr, idx, v%slot, 0, at_line, at_col)
    end subroutine store_element

    recursive subroutine store_section(t, id, rhs)
        integer, intent(in) :: t, id, rhs
        integer :: rt, rr, pc, c
        type(val_t) :: v
        type(subs_t) :: ss
        rt = rank_of(t)
        rr = rank_of(rhs)
        if (rr == 0) then
            v = gen_expr(rhs)
            call locate(t)
            call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
            v = convert(v, syms(id)%ty)
            ss = eval_subscripts(t, id)
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_SET, 0, 0, v%slot, 0, 0, at_line, at_col)
            return
        end if
        call locate(t)
        if (rr /= rt) call error('cannot assign an array of rank '//int_str(int(rr, i8))// &
                                 ' to a section of rank '//int_str(int(rt, i8)))
        v = gen_array(rhs, TY_NONE)
        call locate(t)
        call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
        if (v%ty /= syms(id)%ty) v = convert_array(v, syms(id)%ty)
        if (v%slot == syms(id)%arr) then
            ! x(...) = x: copy first, since the section overlaps the value.
            c = new_temp_array(rr, v%ty)
            pc = emit(OP_ACOPY, c, v%slot, 0, 0, 0, at_line, at_col)
            v%slot = c
        end if
        ss = eval_subscripts(t, id)
        call emit_section(syms(id)%arr, ss)
        pc = emit(OP_SEC_SET, 0, v%slot, 0, 0, 0, at_line, at_col)
    end subroutine store_section

    ! ------------------------------------------------------------ arrays: subscripts
    recursive function eval_subscripts(n, id) result(ss)
        integer, intent(in) :: n, id
        type(subs_t) :: ss
        integer :: dm, k
        type(val_t) :: v
        call check_subscript_count(n, id)
        ss%nd = nkids(n)
        do dm = 1, ss%nd
            k = kid(n, dm)
            call locate(k)
            select case (nodes(k)%kind)
            case (N_KWARG)
                call error('keyword arguments are not valid as array subscripts')
            case (N_RANGE)
                ss%kind(dm) = 2
                ss%s1(dm) = optional_subscript(nodes(k)%a)
                ss%s2(dm) = optional_subscript(nodes(k)%b)
                ss%s3(dm) = optional_subscript(nodes(k)%c)
            case default
                if (rank_of(k) == 0) then
                    ss%kind(dm) = 1
                    ss%s1(dm) = int_subscript(k)
                else
                    v = gen_array(k, TY_NONE)
                    call locate(k)
                    if (.not. is_int(v%ty)) call error('a vector subscript must be INTEGER, not '//type_name(v%ty))
                    ss%kind(dm) = 3
                    ss%s1(dm) = v%slot
                end if
            end select
        end do
        call locate(n)
    end function eval_subscripts

    subroutine check_subscript_count(n, id)
        integer, intent(in) :: n, id
        if (nkids(n) /= syms(id)%rank) &
            call error_at(n, 'array "'//syms(id)%name//'" has rank '//int_str(int(syms(id)%rank, i8))// &
                          ', but '//int_str(int(nkids(n), i8))//trim(merge(' subscript is given  ', &
                          ' subscripts are given', nkids(n) == 1)))
    end subroutine check_subscript_count

    recursive integer function optional_subscript(n) result(slot)
        integer, intent(in) :: n
        slot = 0
        if (n /= 0) slot = int_subscript(n)
    end function optional_subscript

    recursive integer function int_subscript(n) result(slot)
        integer, intent(in) :: n
        type(val_t) :: v
        v = gen_expr(n)
        if (.not. is_int(v%ty)) call error_at(n, 'array subscripts must be INTEGER, not '//type_name(v%ty))
        slot = v%slot
    end function int_subscript

    subroutine emit_section(arr, ss)
        integer, intent(in) :: arr
        type(subs_t), intent(in) :: ss
        integer :: dm, pc
        pc = emit(OP_SEC_BEGIN, 0, arr, 0, 0, 0, at_line, at_col)
        do dm = 1, ss%nd
            select case (ss%kind(dm))
            case (1); pc = emit(OP_SEC_SCALAR, 0, dm, ss%s1(dm), 0, 0, at_line, at_col)
            case (2); pc = emit(OP_SEC_RANGE, ss%s3(dm), dm, ss%s1(dm), ss%s2(dm), 0, at_line, at_col)
            case default; pc = emit(OP_SEC_VECTOR, 0, dm, ss%s1(dm), 0, 0, at_line, at_col)
            end select
        end do
    end subroutine emit_section

    recursive function gen_section_value(n, id) result(av)
        integer, intent(in) :: n, id
        type(val_t) :: av
        integer :: t, pc
        type(subs_t) :: ss
        ss = eval_subscripts(n, id)
        t = new_temp_array(rank_of(n), syms(id)%ty)
        call emit_section(syms(id)%arr, ss)
        pc = emit(OP_SEC_GET, t, 0, 0, 0, 0, at_line, at_col)
        av = val_t(t, syms(id)%ty)
    end function gen_section_value

    ! Linear index slot of the element n (all subscripts scalar) of array id.
    recursive integer function gen_index(n, id) result(idx)
        integer, intent(in) :: n, id
        integer :: dm, s, pc
        call check_subscript_count(n, id)
        idx = new_slot(BANK_INT, '', .false.)
        do dm = 1, nkids(n)
            s = int_subscript(kid(n, dm))
            call locate(n)
            pc = emit(OP_SUBSCRIPT, idx, syms(id)%arr, s, dm, 0, at_line, at_col)
        end do
    end function gen_index

    recursive function gen_element(n, id) result(v)
        integer, intent(in) :: n, id
        type(val_t) :: v
        integer :: idx, pc
        idx = gen_index(n, id)
        v = temp(syms(id)%ty)
        pc = emit(OP_ALOAD, v%slot, syms(id)%arr, idx, 0, 0, at_line, at_col)
    end function gen_element

    ! ------------------------------------------------------------ arrays: constructors
    integer function base_type(base, kexpr) result(ty)
        integer, intent(in) :: base, kexpr
        integer :: k
        k = merge(8, 4, base == BASE_DOUBLE .or. base == BASE_DCOMPLEX)
        if (base == BASE_CHARACTER) k = 1
        if (kexpr /= 0) k = int(const_int(kexpr))
        select case (base)
        case (BASE_CHARACTER)
            if (k /= 1) call error('CHARACTER kind '//int_str(int(k, i8))//' is not supported (use 1)')
            ty = TY_STR
        case (BASE_INTEGER)
            if (k /= 4 .and. k /= 8) call error('INTEGER kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
            ty = int_type(k)
        case (BASE_REAL, BASE_DOUBLE)
            if (k /= 4 .and. k /= 8) call error('REAL kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
            ty = real_type(k)
        case (BASE_COMPLEX, BASE_DCOMPLEX)
            if (k /= 4 .and. k /= 8) call error('COMPLEX kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
            ty = complex_type(k)
        case default
            if (k /= 4) call error('LOGICAL kind '//int_str(int(k, i8))//' is not supported (use 4)')
            ty = TY_L
        end select
    end function base_type

    recursive function gen_constructor(n) result(av)
        integer, intent(in) :: n
        type(val_t) :: av
        integer :: t, ty, pc
        logical :: typed
        t = new_temp_array(1, TY_NONE)
        ty = TY_NONE
        typed = nodes(n)%op /= 0
        if (typed) ty = base_type(nodes(n)%op, nodes(n)%a)
        if (typed .and. ty == TY_STR) then
            ! [character(len=n) :: ...]: elements padded or truncated to n.
            prog%arrays(t)%clen = 1
            if (nodes(n)%b /= 0) prog%arrays(t)%clen = int(max(const_int(nodes(n)%b), 0_i8))
        end if
        call locate(n)
        pc = emit(OP_ACON_BEGIN, t, 0, 0, 0, 0, at_line, at_col)
        call cons_items(n, t, ty, typed)
        call locate(n)
        pc = emit(OP_ACON_END, t, 0, 0, 0, 0, at_line, at_col)
        call set_array_type(t, ty)
        av = val_t(t, ty)
    end function gen_constructor

    recursive subroutine cons_items(parent, t, ty, typed)
        integer, intent(in) :: parent, t
        integer, intent(inout) :: ty
        logical, intent(in) :: typed
        integer :: i, item, pc
        type(val_t) :: v
        do i = 1, nkids(parent)
            item = kid(parent, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                call gen_implied_do(item, 2, t, ty, typed)
            else if (rank_of(item) == 0) then
                v = gen_expr(item)
                call locate(item)
                call item_type(v%ty)
                if (typed) v = convert(v, ty)
                pc = emit(OP_ACON_PUSH, t, v%slot, 0, 0, 0, at_line, at_col)
            else
                v = gen_array(item, TY_NONE)
                call locate(item)
                call item_type(v%ty)
                if (typed .and. v%ty /= ty) v = convert_array(v, ty)
                pc = emit(OP_ACON_APPEND, t, v%slot, 0, 0, 0, at_line, at_col)
            end if
        end do
    contains
        subroutine item_type(xt)
            integer, intent(in) :: xt
            if (typed) then
                if ((xt == TY_L) .neqv. (ty == TY_L)) &
                    call error('a '//type_name(xt)//' item cannot be in a '//type_name(ty)//' array constructor')
            else if (ty == TY_NONE) then
                ty = xt
            else if (xt /= ty) then
                call error('the items of an array constructor must have the same type and kind, not '// &
                           type_name(ty)//' and '//type_name(xt)//'; give a type, as in [real(8) :: ...]')
            end if
        end subroutine item_type
    end subroutine cons_items

    ! Implied-DO in an output list (mode 1) or in array constructor t (mode 2).
    ! In an output list the DO variable is the program's variable; in a
    ! constructor it is a new variable whose scope is the implied-DO.
    recursive subroutine gen_implied_do(n, mode, t, ty, typed)
        integer, intent(in) :: n, mode, t
        integer, intent(inout) :: ty
        logical, intent(in) :: typed
        integer :: var, vty, id, k, pc, test, body, next, saved_scope
        type(val_t) :: start, finish, step, trips
        character(:), allocatable :: vname
        var = nodes(n)%a
        vname = nodes(var)%name
        call locate(var)
        id = 0
        if (mode == 1 .or. mode == 3) then
            id = variable(vname)
            vty = syms(id)%ty
            if (syms(id)%is_param) call error('PARAMETER "'//vname//'" cannot be an implied-DO variable')
            if (syms(id)%active_do) call error('"'//vname//'" is already the variable of an enclosing DO')
            call check_not_intent_in(id)
        else
            id = lookup(vname)
            if (id > 0) then
                vty = syms(id)%ty
                if (syms(id)%is_param) call error('PARAMETER "'//vname//'" cannot be an implied-DO variable')
            else
                if (scopes(cur_scope)%implicit_none) call error('undeclared variable "'//vname//'"'//implicit_hint())
                vty = implicit_type(vname)
            end if
        end if
        if (id > 0) then
            if (syms(id)%rank > 0) call error('the implied-DO variable must be a scalar')
        end if
        if (.not. is_int(vty)) call error('the implied-DO variable must be INTEGER, not '//type_name(vty))
        k = kind_of(vty)
        start = numeric_operand(nodes(n)%b, 'implied-DO start')
        start = convert(start, vty)
        finish = numeric_operand(nodes(n)%c, 'implied-DO end')
        finish = convert(finish, vty)
        if (nodes(n)%d /= 0) then
            step = numeric_operand(nodes(n)%d, 'implied-DO step')
            step = convert(step, vty)
        else
            step = constant_int(1_i8, vty)
        end if
        call locate(n)
        trips = temp(TY_I8)
        pc = emit(OP_DO_TRIP, trips%slot, start%slot, finish%slot, step%slot, k, at_line, at_col)
        saved_scope = cur_scope
        if (mode == 2) then
            cur_scope = push_scope(cur_scope)
            id = add_symbol(vname, vty, new_slot(BANK_INT, vname, .false.), .false.)
            syms(id)%is_implied = .true.
        end if
        pc = emit(OP_MOVI, syms(id)%slot, start%slot, 0, 0, 0, at_line, at_col)
        test = emit(OP_DO_TEST, 0, trips%slot, 0, 0, 0, at_line, at_col)
        body = prog%nc + 1
        syms(id)%active_do = .true.
        if (mode == 1) then
            call print_items(n)
        else if (mode == 3) then
            call read_items(n)
        else
            call cons_items(n, t, ty, typed)
        end if
        syms(id)%active_do = .false.
        call locate(n)
        next = emit(OP_DO_NEXT, body, trips%slot, syms(id)%slot, step%slot, k, at_line, at_col)
        call patch_target(test, prog%nc + 1)
        cur_scope = saved_scope
    end subroutine gen_implied_do

    ! ------------------------------------------------------------ arrays: ALLOCATE
    recursive subroutine gen_allocate(s)
        integer, intent(in) :: s
        integer :: i, k, stat, id, dm, spec, pc, sid, source, adt, sdt2, hsrc, hdt2, jskip
        logical :: fpoly
        type(val_t) :: lo, hi
        stat = 0
        source = 0
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind /= N_KWARG) cycle
            call locate(k)
            select case (nodes(k)%name)
            case ('stat')
                if (nodes(nodes(k)%a)%kind /= N_NAME) call error('STAT= needs an INTEGER variable')
                sid = variable(nodes(nodes(k)%a)%name)
                if (syms(sid)%rank > 0 .or. .not. is_int(syms(sid)%ty) .or. syms(sid)%is_param .or. &
                    syms(sid)%intent_in .or. syms(sid)%proc > 0) &
                    call error('STAT= needs an INTEGER variable')
                call check_not_intent_in(sid)
                stat = syms(sid)%slot
            case ('source')
                if (nodes(s)%kind /= N_ALLOCATE) call error('SOURCE= is only for ALLOCATE')
                source = nodes(k)%a
            case ('errmsg', 'mold')
                call error(upper(nodes(k)%name)//'= is not supported yet')
            case default
                call error('unknown option '//upper(nodes(k)%name)//'=')
            end select
        end do
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_KWARG) cycle
            call locate(k)
            if (nodes(k)%kind == N_NAME .and. nodes(s)%kind == N_DEALLOCATE .and. nfinals_total > 0) then
                ! An allocatable array of structures is finalized first.
                id = lookup(nodes(k)%name)
                if (id > 0) then
                    if (syms(id)%ty == TY_DT .and. syms(id)%rank > 0) then
                        if (fin_static(syms(id)%dt)) call finalize_entity(nodes(k)%name)
                    end if
                end if
            end if
            if (nodes(k)%kind == N_NAME .or. nodes(k)%kind == N_CALL) then
                id = lookup(nodes(k)%name)
                if (id > 0) then
                    if (is_class_array(id)) then
                        call class_array_alloc(k, id)
                        if (stat /= 0) then
                            lo = constant_int(0_i8, TY_I4)
                            pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                        end if
                        cycle
                    end if
                end if
            end if
            if (is_any_node(k)) then
                if (nodes(s)%kind == N_ALLOCATE) then
                    if (source == 0 .and. nodes(s)%name == '') &
                        call error('ALLOCATE of CLASS(*) "'//nodes(k)%name//'" needs a type or SOURCE=')
                    if (source /= 0) then
                        call any_store(k, source)
                    else
                        ! ALLOCATE (t :: x): a new object of t, with its default values.
                        adt = find_type(nodes(s)%name)
                        spec = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
                        nodes(spec)%name = nodes(s)%name
                        call any_store(k, spec)
                    end if
                else
                    lo = gen_expr(k)
                    call locate(k)
                    pc = emit(OP_ANY_FREE, 0, lo%slot, 0, 0, 0, at_line, at_col)
                    spec = new_node(N_INT, nodes(k)%line, nodes(k)%col)
                    nodes(spec)%name = '0'
                    call raw_store(k, spec)
                end if
                cycle
            end if
            sid = dt_handle(k, dm)
            if (sid /= 0) then
                if (nodes(s)%kind == N_ALLOCATE) then
                    adt = dm
                    if (nodes(s)%name /= '') then
                        adt = find_type(nodes(s)%name)
                        if (.not. extends_type(adt, dm)) call error(dt_name(adt)//' does not extend '//dt_name(dm))
                    end if
                    if (source /= 0) then
                        if (.not. is_struct(source, sdt2)) call error('SOURCE= must be of derived type here')
                        hsrc = dt_handle(source, hdt2)
                        if (hsrc /= 0 .and. nodes(s)%name == '') then
                            ! A polymorphic source: a copy of its object.
                            if (.not. extends_type(hdt2, dm)) call error(dt_name(hdt2)//' does not extend '//dt_name(dm))
                            jskip = alloc_check(k, sid)
                            call copy_owned(sid, hsrc, hdt2)
                            if (stat /= 0) then
                                lo = constant_int(0_i8, TY_I4)
                                pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                            end if
                            if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
                            cycle
                        end if
                        if (nodes(s)%name == '') adt = sdt2
                        if (.not. extends_type(adt, dm)) call error(dt_name(adt)//' does not extend '//dt_name(dm))
                    end if
                    if (adt /= dm) then
                        ! An object of another (extended) type: only CLASS may hold it.
                        id = lookup(nodes(k)%name)
                        if (id > 0) then
                            if (.not. syms(id)%is_class) call error('"'//syms(id)%name//'" is not polymorphic (CLASS)')
                        end if
                    end if
                    jskip = alloc_check(k, sid)
                    call heap_new(sid, adt)
                    if (source /= 0) then
                        into_object = .true.
                        call emit_assignment(heap_element(adt, sid), source)
                        into_object = .false.
                    end if
                    if (stat /= 0) then
                        lo = constant_int(0_i8, TY_I4)
                        pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                    end if
                    if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
                    cycle
                else
                    ! The object is finalized and freed (for reuse); the pointer
                    ! becomes null.
                    sid = dt_handle(k, dm, fpoly)
                    if (needs_final(dm, fpoly)) call finalize_handle(sid, dm, fpoly)
                    lo = gen_expr(sid)
                    call locate(k)
                    pc = emit(OP_HFREE, 0, dtypes(dm)%root, lo%slot, 0, 0, at_line, at_col)
                    spec = new_node(N_INT, nodes(k)%line, nodes(k)%col)
                    nodes(spec)%name = '0'
                    call emit_assignment(sid, spec)
                end if
                if (stat /= 0) then
                    lo = constant_int(0_i8, TY_I4)
                    pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                end if
                cycle
            end if
            if (nodes(s)%kind == N_ALLOCATE) then
                if (nodes(k)%kind == N_NAME) then
                    id = lookup(nodes(k)%name)
                    if (id > 0) then
                        if (syms(id)%ptr_scalar) then
                            ! A scalar pointer: a new element of its own.
                            call check_not_intent_in(id)
                            pc = emit(OP_PNULLIFY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
                            lo = constant_int(1_i8, TY_I8)
                            pc = emit(OP_ADIM, 0, 1, lo%slot, lo%slot, 0, at_line, at_col)
                            pc = emit(OP_ALLOC, 0, syms(id)%arr, stat, 0, 0, at_line, at_col)
                            cycle
                        end if
                    end if
                    call error('ALLOCATE of "'//nodes(k)%name//'" needs bounds, as in '//nodes(k)%name//'(n)')
                end if
                if (nodes(k)%kind /= N_CALL) call error('expected an array to allocate')
                id = alloc_target(k)
                ! A pointer gets new storage, whatever it was associated with.
                if (syms(id)%is_pointer) pc = emit(OP_PNULLIFY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
                call check_subscript_count(k, id)
                if (syms(id)%ty == TY_DT) then
                    call allocate_dt(k, id, stat)
                    cycle
                end if
                do dm = 1, nkids(k)
                    spec = kid(k, dm)
                    if (nodes(spec)%kind == N_RANGE) then
                        if (nodes(spec)%a == 0 .or. nodes(spec)%b == 0 .or. nodes(spec)%c /= 0) &
                            call error_at(spec, 'an ALLOCATE bound must have the form hi or lo:hi')
                        lo = bound_value(nodes(spec)%a)
                        hi = bound_value(nodes(spec)%b)
                    else if (nodes(spec)%kind == N_KWARG) then
                        call error_at(spec, 'unexpected keyword in ALLOCATE bounds')
                    else
                        lo = constant_int(1_i8, TY_I8)
                        hi = bound_value(spec)
                    end if
                    call locate(k)
                    pc = emit(OP_ADIM, 0, dm, lo%slot, hi%slot, 0, at_line, at_col)
                end do
                pc = emit(OP_ALLOC, 0, syms(id)%arr, stat, 0, 0, at_line, at_col)
            else
                if (nodes(k)%kind /= N_NAME) call error('DEALLOCATE takes array names, without subscripts')
                id = lookup(nodes(k)%name)
                if (id > 0) then
                    if (syms(id)%is_pointer) then
                        call check_not_intent_in(id)
                        pc = emit(OP_PDEALLOC, 0, syms(id)%arr, stat, 0, 0, at_line, at_col)
                        cycle
                    end if
                    if (syms(id)%rank == 0 .and. syms(id)%cdeferred .and. syms(id)%proc == 0) then
                        ! A deferred-length CHARACTER scalar becomes unallocated.
                        call check_not_intent_in(id)
                        pc = emit(OP_UNDEF, 0, syms(id)%slot, BANK_CHAR, 0, 0, at_line, at_col)
                        cycle
                    end if
                end if
                id = alloc_target(k)
                if (syms(id)%ty == TY_DT) then
                    do dm = 1, dtypes(syms(id)%dt)%nleaf
                        sid = lookup(syms(id)%name//'%'//dtypes(syms(id)%dt)%leaves(dm)%path)
                        pc = emit(OP_DEALLOC, 0, syms(sid)%arr, stat, 0, 0, at_line, at_col)
                    end do
                    cycle
                end if
                pc = emit(OP_DEALLOC, 0, syms(id)%arr, stat, 0, 0, at_line, at_col)
            end if
        end do
    contains
        integer function alloc_target(e) result(tid)
            integer, intent(in) :: e
            tid = lookup(nodes(e)%name)
            if (tid == 0) call error('"'//nodes(e)%name//'" is not declared')
            if (.not. (syms(tid)%is_alloc .or. syms(tid)%is_pointer)) &
                call error('"'//nodes(e)%name//'" is not an ALLOCATABLE array or a pointer')
            call check_not_intent_in(tid)
        end function alloc_target

        function bound_value(e) result(v)
            integer, intent(in) :: e
            type(val_t) :: v
            v = gen_expr(e)
            if (.not. is_int(v%ty)) call error_at(e, 'array bounds must be INTEGER, not '//type_name(v%ty))
        end function bound_value

        ! ALLOCATE of an array of derived type: every leaf, with the leaf's own
        ! dimensions first, then the bounds given.
        subroutine allocate_dt(k, id, stat)
            integer, intent(in) :: k, id, stat
            integer :: dm, spec, m, lid, ipc, r, nb
            type(val_t) :: lo(MAX_RANK), hi(MAX_RANK), l, h
            type(leaf_t) :: lf
            nb = nkids(k)
            do dm = 1, nb
                spec = kid(k, dm)
                if (nodes(spec)%kind == N_RANGE) then
                    if (nodes(spec)%a == 0 .or. nodes(spec)%b == 0 .or. nodes(spec)%c /= 0) &
                        call error_at(spec, 'an ALLOCATE bound must have the form hi or lo:hi')
                    lo(dm) = bound_value(nodes(spec)%a)
                    hi(dm) = bound_value(nodes(spec)%b)
                else
                    lo(dm) = constant_int(1_i8, TY_I8)
                    hi(dm) = bound_value(spec)
                end if
            end do
            call locate(k)
            do m = 1, dtypes(syms(id)%dt)%nleaf
                lf = dtypes(syms(id)%dt)%leaves(m)
                lid = lookup(syms(id)%name//'%'//lf%path)
                r = lf%rank
                do dm = 1, r
                    l = constant_int(lf%lo(dm), TY_I8)
                    h = constant_int(lf%lo(dm) + lf%ext(dm) - 1, TY_I8)
                    ipc = emit(OP_ADIM, 0, dm, l%slot, h%slot, 0, at_line, at_col)
                end do
                do dm = 1, nb
                    ipc = emit(OP_ADIM, 0, r + dm, lo(dm)%slot, hi(dm)%slot, 0, at_line, at_col)
                end do
                ipc = emit(OP_ALLOC, 0, syms(lid)%arr, stat, 0, 0, at_line, at_col)
                if (lf%init_slot /= 0) ipc = emit(OP_AFILL, 0, syms(lid)%arr, lf%init_slot, 0, 0, at_line, at_col)
            end do
        end subroutine allocate_dt
        ! For an ALLOCATABLE handle sh (of item ak): the check that it is not
        ! allocated yet, and the jump over the allocation when it is (0 for a
        ! pointer, which may be allocated again).
        recursive integer function alloc_check(ak, sh) result(j)
            integer, intent(in) :: ak, sh
            integer :: aid, msg, ipc
            type(val_t) :: hv, ok
            j = 0
            if (nodes(ak)%kind /= N_NAME) return
            aid = lookup(nodes(ak)%name)
            if (aid == 0) return
            if (.not. syms(aid)%is_alloc) return
            hv = gen_expr(sh)
            call locate(ak)
            ok = temp(TY_L)
            msg = new_string('"'//nodes(ak)%name//'" is already allocated')
            ipc = emit(OP_HCHECK, ok%slot, hv%slot, stat, msg, 0, at_line, at_col)
            j = emit(OP_JMPF, 0, ok%slot, 0, 0, 0, at_line, at_col)
        end function alloc_check

        ! ALLOCATE or DEALLOCATE of CLASS array k (symbol cid): its handles,
        ! and an object for each.
        recursive subroutine class_array_alloc(k, cid)
            integer, intent(in) :: k, cid
            integer :: cdm, cadt, sdt, hs, hdt, iv, top, jexit, hid, ipc
            character(:), allocatable :: hname
            type(val_t) :: hv
            hname = syms(cid)%name//'$h'
            cdm = syms(cid)%ptr_dt
            if (nodes(s)%kind /= N_ALLOCATE) then
                if (nodes(k)%kind /= N_NAME) call error('DEALLOCATE needs the whole array "'//nodes(k)%name//'"')
                call loop_begin(hname, iv, top, jexit)
                if (needs_final(cdm, .true.)) call finalize_handle(element_of(hname, iv), cdm, .true., 1)
                hv = gen_expr(element_of(hname, iv))
                ipc = emit(OP_HFREE, 0, dtypes(cdm)%root, hv%slot, 0, 0, at_line, at_col)
                call loop_end(iv, top, jexit)
                call alloc_handles(N_DEALLOCATE, hname, 0)
                return
            end if
            if (nodes(k)%kind /= N_CALL) call error('ALLOCATE of "'//nodes(k)%name//'" needs bounds, as in '// &
                                                    nodes(k)%name//'(n)')
            if (.not. syms(cid)%is_alloc) call error('"'//nodes(k)%name//'" is not ALLOCATABLE')
            call check_not_intent_in(cid)
            cadt = cdm
            if (nodes(s)%name /= '') then
                cadt = find_type(nodes(s)%name)
                if (.not. extends_type(cadt, cdm)) call error(dt_name(cadt)//' does not extend '//dt_name(cdm))
            end if
            hs = 0
            hdt = 0
            if (source /= 0) then
                if (rank_of(source) > 0) call error('an array SOURCE= for a CLASS array is not supported yet')
                if (.not. is_struct(source, sdt)) call error('SOURCE= must be of derived type here')
                hs = dt_handle(source, hdt)
                if (hs /= 0 .and. nodes(s)%name == '') then
                    if (.not. extends_type(hdt, cdm)) call error(dt_name(hdt)//' does not extend '//dt_name(cdm))
                else
                    hs = 0
                    if (nodes(s)%name == '') cadt = sdt
                    if (.not. extends_type(cadt, cdm)) call error(dt_name(cadt)//' does not extend '//dt_name(cdm))
                end if
            end if
            if (hs == 0 .and. dtypes(cadt)%abstract) call error('cannot allocate an object of ABSTRACT '//dt_name(cadt))
            call alloc_handles(N_ALLOCATE, hname, k)
            call loop_begin(hname, iv, top, jexit)
            hid = hidden_handle()
            if (hs /= 0) then
                call clone_object(hid, hs, hdt)
            else
                call heap_new(name_node_of(hid), cadt)
                if (source /= 0) call emit_assignment(heap_element(cadt, name_node_of(hid)), source)
            end if
            call emit_assignment(element_of(hname, iv), name_node_of(hid))
            call loop_end(iv, top, jexit)
        end subroutine class_array_alloc
    end subroutine gen_allocate

    ! ------------------------------------------------------------ arrays: intrinsics
    ! Array intrinsics whose result is a scalar.
    recursive function gen_array_intrinsic_scalar(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        integer :: actual(6), pc, id, first, h, hdt
        type(val_t) :: bi, one, x, y
        character(:), allocatable :: name
        name = nodes(n)%name
        call array_args(n, actual)
        call locate(n)
        select case (name)
        case ('size', 'lbound', 'ubound')
            if (actual(3) /= 0) call error('KIND= is not supported yet for '//upper(name))
            if (rank_of(actual(1)) == 0) call error('the ARRAY argument of '//upper(name)//' must be an array')
            v = array_inquiry(name, actual(1), actual(2))
        case ('allocated')
            h = dt_handle(actual(1), hdt)
            if (is_any_node(actual(1))) h = actual(1)
            if (h /= 0) then
                ! A CLASS allocatable: its handle is not 0.
                x = gen_expr(h)
                call locate(n)
                y = constant_int(0_i8, x%ty)
                v = temp(TY_L)
                pc = emit(OP_INE, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
                return
            end if
            if (nodes(actual(1))%kind /= N_NAME) call error('the argument of ALLOCATED must be the name of an array')
            id = lookup(nodes(actual(1))%name)
            if (id == 0) call error('"'//nodes(actual(1))%name//'" is not declared')
            if (syms(id)%rank == 0 .and. syms(id)%cdeferred) then
                v = temp(TY_L)
                pc = emit(OP_CDEFINED, v%slot, syms(id)%slot, 0, 0, 0, at_line, at_col)
                return
            end if
            if (.not. syms(id)%is_alloc) call error('"'//nodes(actual(1))%name//'" is not an ALLOCATABLE array')
            if (syms(id)%ty == TY_DT) id = proxy_leaf(id)
            v = temp(TY_L)
            pc = emit(OP_ALLOCATED, v%slot, syms(id)%arr, 0, 0, 0, at_line, at_col)
        case ('sum', 'product', 'maxval', 'minval')
            if (actual(2) /= 0) call check_dim_one(actual(2))
            v = gen_reduction(name, actual(1), actual(3))
        case ('count', 'any', 'all')
            if (actual(3) /= 0) call error('KIND= is not supported yet for COUNT')
            if (actual(2) /= 0) call check_dim_one(actual(2))
            v = gen_reduction(name, actual(1), 0)
        case ('maxloc', 'minloc', 'findloc')
            if (name == 'findloc') then
                if (actual(5) /= 0) call error('KIND= is not supported yet for FINDLOC')
                call check_dim_one(actual(3))
                call gen_location(name, actual(1), actual(4), bi, first, actual(2), actual(6))
            else
                if (actual(4) /= 0) call error('KIND= is not supported yet for '//upper(name))
                call check_dim_one(actual(2))
                call gen_location(name, actual(1), actual(3), bi, first, back_node=actual(5))
            end if
            call locate(n)
            v = temp(TY_I4)
            one = constant_int(1_i8, TY_I4)
            pc = emit(OP_IADD, v%slot, bi%slot, one%slot, 0, 4, at_line, at_col)
        case default
            v = gen_dot_product(actual(1), actual(2))
        end select
    contains
        subroutine check_dim_one(dnode)
            integer, intent(in) :: dnode
            integer(i8) :: dv
            dv = const_int(dnode)
            call locate(n)
            if (dv /= 1) call error('DIM='//int_str(dv)//' is out of range for an array of rank 1')
        end subroutine check_dim_one
    end function gen_array_intrinsic_scalar

    ! SIZE, LBOUND or UBOUND, with an optional DIM. For an explicit-shape
    ! array the answer is a constant when DIM is absent or constant.
    recursive function array_inquiry(name, arg, dnode) result(v)
        character(*), intent(in) :: name
        integer, intent(in) :: arg, dnode
        type(val_t) :: v, dv, av
        integer :: id, a, pc, ds, dm, r
        integer(i8) :: value, lo, ext
        logical :: static
        if (nodes(arg)%kind == N_NAME) then
            id = named(arg)
            if (syms(id)%ty == TY_DT) id = proxy_leaf(id)
            a = syms(id)%arr
            static = prog%arrays(a)%is_static
        else
            av = gen_array(arg, TY_NONE)
            a = av%slot
            static = .false.
        end if
        call locate(arg)
        r = prog%arrays(a)%rank
        if (static .and. (dnode == 0 .or. const_mode)) then
            if (dnode == 0) then
                value = product(prog%arrays(a)%ext(1:r))
            else
                value = const_int(dnode)
                call locate(arg)
                if (value < 1 .or. value > r) &
                    call error('DIM='//int_str(value)//' is out of range for an array of rank '//int_str(int(r, i8)))
                dm = int(value)
                lo = prog%arrays(a)%lo(dm)
                ext = prog%arrays(a)%ext(dm)
                select case (name)
                case ('size'); value = ext
                case ('lbound'); value = merge(1_i8, lo, ext == 0)
                case default; value = merge(0_i8, lo + ext - 1, ext == 0)
                end select
            end if
            if (value > 2147483647_i8 .or. value < -2147483648_i8) &
                call error('the result of '//upper(name)//' does not fit in INTEGER(4)')
            v = constant_int(value, TY_I4)
            return
        end if
        ds = 0
        if (dnode /= 0) then
            dv = gen_expr(dnode)
            if (.not. is_int(dv%ty)) call error_at(dnode, 'DIM must be INTEGER')
            ds = dv%slot
        end if
        call locate(arg)
        v = temp(TY_I4)
        select case (name)
        case ('size'); pc = emit(OP_SIZE, v%slot, a, ds, 0, 0, at_line, at_col)
        case ('lbound'); pc = emit(OP_LBOUND, v%slot, a, ds, 0, 0, at_line, at_col)
        case default; pc = emit(OP_UBOUND, v%slot, a, ds, 0, 0, at_line, at_col)
        end select
    end function array_inquiry

    ! SUM, PRODUCT, MAXVAL, MINVAL (optionally with MASK), COUNT, ANY or ALL
    ! of a whole array expression, as an element loop with an accumulator.
    recursive function gen_reduction(name, src, mask) result(acc)
        character(*), intent(in) :: name
        integer, intent(in) :: src, mask
        type(val_t) :: acc
        integer :: lid, base, init, jskip, j, pc, first, saved_loop, saved_idx
        type(loop_t) :: lp
        type(val_t) :: e, m, c, z, one
        call locate(src)
        if (rank_of(src) == 0) call error('the argument of '//upper(name)//' must be an array')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(src, lid)
        if (mask /= 0) then
            if (rank_of(mask) > 0 .and. rank_of(mask) /= rank_of(src)) &
                call error_at(mask, 'the MASK argument of '//upper(name)//' must conform to its ARRAY argument')
            call prepare(mask, lid)
        end if
        call locate(src)
        call emit_conforms(base)
        first = leaves(base + 1)
        init = emit(OP_NOP, 0, 0, 0, 0, 0, at_line, at_col)
        call loop_open(first, lid, lp)
        jskip = 0
        if (mask /= 0) then
            m = gen_expr(mask)
            if (m%ty /= TY_L) call error_at(mask, 'the MASK argument of '//upper(name)//' must be LOGICAL')
            jskip = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        end if
        e = gen_expr(src)
        call locate(src)
        select case (name)
        case ('sum', 'product')
            if (.not. is_numeric(e%ty)) &
                call error('the argument of '//upper(name)//' must be numeric, not '//type_name(e%ty))
            acc = temp(e%ty)
            pc = emit(arith_code(merge(OP_ADD, OP_MUL, name == 'sum'), e%ty), acc%slot, acc%slot, e%slot, 0, &
                      kind_of(e%ty), at_line, at_col)
            if (is_int(e%ty)) then
                z = constant_int(merge(0_i8, 1_i8, name == 'sum'), e%ty)
            else
                z = constant_real(merge(0.0_dp, 1.0_dp, name == 'sum'), e%ty)
            end if
        case ('maxval', 'minval')
            if (.not. is_numeric(e%ty) .or. is_complex(e%ty)) &
                call error('the argument of '//upper(name)//' must be INTEGER or REAL, not '//type_name(e%ty))
            acc = temp(e%ty)
            c = temp(TY_L)
            pc = emit(compare_op(merge(OP_GT, OP_LT, name == 'maxval'), is_int(e%ty)), c%slot, e%slot, acc%slot, 0, 0, &
                      at_line, at_col)
            j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            pc = emit(mov_op(e%ty), acc%slot, e%slot, 0, 0, 0, at_line, at_col)
            call patch_target(j, prog%nc + 1)
            z = extreme(e%ty, name == 'maxval')
        case ('count')
            if (e%ty /= TY_L) call error('the argument of COUNT must be LOGICAL, not '//type_name(e%ty))
            acc = temp(TY_I4)
            one = constant_int(1_i8, TY_I4)
            j = emit(OP_JMPF, 0, e%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_IADD, acc%slot, acc%slot, one%slot, 0, 4, at_line, at_col)
            call patch_target(j, prog%nc + 1)
            z = constant_int(0_i8, TY_I4)
        case default
            if (e%ty /= TY_L) call error('the argument of '//upper(name)//' must be LOGICAL, not '//type_name(e%ty))
            acc = temp(TY_L)
            j = emit(merge(OP_JMPF, OP_JMPT, name == 'any'), 0, e%slot, 0, 0, 0, at_line, at_col)
            z = logical_const(name == 'any')
            pc = emit(OP_MOVL, acc%slot, z%slot, 0, 0, 0, at_line, at_col)
            call patch_target(j, prog%nc + 1)
            z = logical_const(name /= 'any')
        end select
        if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
        call loop_close(lp)
        call set_instr(init, mov_op(acc%ty), acc%slot, z%slot, 0, 0, 0)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
    end function gen_reduction

    ! Starting value of MAXVAL (lowest) or MINVAL (highest), which is also the
    ! result for an empty array, as in gfortran.
    function extreme(ty, lowest) result(v)
        integer, intent(in) :: ty
        logical, intent(in) :: lowest
        type(val_t) :: v
        select case (ty)
        case (TY_I4); v = constant_int(merge(-2147483648_i8, 2147483647_i8, lowest), ty)
        case (TY_I8); v = constant_int(merge(-huge(1_i8) - 1_i8, huge(1_i8), lowest), ty)
        case (TY_R4); v = constant_real(merge(-1.0_dp, 1.0_dp, lowest)*real(huge(1.0_sp), dp), ty)
        case default; v = constant_real(merge(-1.0_dp, 1.0_dp, lowest)*huge(1.0_dp), ty)
        end select
    end function extreme

    ! Scan for MAXLOC or MINLOC: bi receives the 0-based linear index of the
    ! first extreme element, or -1; first is the array giving the shape.
    recursive subroutine gen_location(name, src, mask, bi, first, value, back_node)
        character(*), intent(in) :: name
        integer, intent(in) :: src, mask
        type(val_t), intent(out) :: bi
        integer, intent(out) :: first
        integer, intent(in), optional :: value, back_node
        integer :: lid, base, jskip, jt, js, pc, saved_loop, saved_idx, op, ct
        logical :: back
        type(loop_t) :: lp
        type(val_t) :: e, m, c, found, best, f, minus1, vv, x, y
        call locate(src)
        if (rank_of(src) == 0) call error('the ARRAY argument of '//upper(name)//' must be an array')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(src, lid)
        if (mask /= 0) then
            if (rank_of(mask) > 0 .and. rank_of(mask) /= rank_of(src)) &
                call error_at(mask, 'the MASK argument of '//upper(name)//' must conform to its ARRAY argument')
            call prepare(mask, lid)
        end if
        call locate(src)
        call emit_conforms(base)
        first = leaves(base + 1)
        ! BACK=.true.: the last position rather than the first (a constant).
        back = .false.
        if (present(back_node)) then
            if (back_node /= 0) then
                vv = val_t(const_value(back_node, TY_L, 'BACK'), TY_L)
                back = prog%linit(vv%slot)
                call locate(src)
            end if
        end if
        if (name == 'findloc') then
            if (rank_of(value) > 0) call error_at(value, 'the VALUE argument of FINDLOC must be a scalar')
            vv = gen_expr(value)
            call locate(src)
        end if
        found = temp(TY_L)
        f = logical_const(.false.)
        pc = emit(OP_MOVL, found%slot, f%slot, 0, 0, 0, at_line, at_col)
        bi = temp(TY_I8)
        minus1 = constant_int(-1_i8, TY_I8)
        pc = emit(OP_MOVI, bi%slot, minus1%slot, 0, 0, 0, at_line, at_col)
        call loop_open(first, lid, lp)
        jskip = 0
        if (mask /= 0) then
            m = gen_expr(mask)
            if (m%ty /= TY_L) call error_at(mask, 'the MASK argument of '//upper(name)//' must be LOGICAL')
            jskip = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        end if
        e = gen_expr(src)
        call locate(src)
        if (name == 'findloc') then
            ! A match takes the position: the first one, or with BACK the last.
            c = temp(TY_L)
            if (e%ty == TY_STR .and. vv%ty == TY_STR) then
                pc = emit(OP_CCMP, c%slot, e%slot, vv%slot, 1, 0, at_line, at_col)
            else if (e%ty == TY_L .and. vv%ty == TY_L) then
                pc = emit(OP_LEQV, c%slot, e%slot, vv%slot, 0, 0, at_line, at_col)
            else if (is_numeric(e%ty) .and. is_numeric(vv%ty)) then
                ct = common_type(e%ty, vv%ty)
                x = convert(e, ct)
                y = convert(vv, ct)
                pc = emit(compare_op(OP_EQ, is_int(ct)), c%slot, x%slot, y%slot, 0, 0, at_line, at_col)
            else
                call error('the VALUE argument of FINDLOC must have the type of its ARRAY argument')
            end if
            js = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            jt = 0
            if (.not. back) jt = emit(OP_JMPT, 0, found%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_MOVI, bi%slot, cur_idx, 0, 0, 0, at_line, at_col)
            f = logical_const(.true.)
            pc = emit(OP_MOVL, found%slot, f%slot, 0, 0, 0, at_line, at_col)
            call patch_target(js, prog%nc + 1)
            if (jt /= 0) call patch_target(jt, prog%nc + 1)
            if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
            call loop_close(lp)
            nleaves = base
            cur_loop = saved_loop
            cur_idx = saved_idx
            return
        end if
        if (.not. is_numeric(e%ty)) &
            call error('the argument of '//upper(name)//' must be numeric, not '//type_name(e%ty))
        best = temp(e%ty)
        jt = emit(OP_JMPF, 0, found%slot, 0, 0, 0, at_line, at_col)
        c = temp(TY_L)
        if (name == 'maxloc') then
            op = merge(OP_GE, OP_GT, back)
        else
            op = merge(OP_LE, OP_LT, back)
        end if
        pc = emit(compare_op(op, is_int(e%ty)), c%slot, e%slot, best%slot, 0, 0, at_line, at_col)
        js = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        call patch_target(jt, prog%nc + 1)
        pc = emit(mov_op(e%ty), best%slot, e%slot, 0, 0, 0, at_line, at_col)
        pc = emit(OP_MOVI, bi%slot, cur_idx, 0, 0, 0, at_line, at_col)
        f = logical_const(.true.)
        pc = emit(OP_MOVL, found%slot, f%slot, 0, 0, 0, at_line, at_col)
        call patch_target(js, prog%nc + 1)
        if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
    end subroutine gen_location

    recursive function gen_dot_product(a, b) result(acc)
        integer, intent(in) :: a, b
        type(val_t) :: acc
        integer :: lid, base, init, j1, j2, pc, saved_loop, saved_idx
        type(loop_t) :: lp
        type(val_t) :: x, y, p, z
        call locate(a)
        if (rank_of(a) /= 1 .or. rank_of(b) /= 1) call error('the arguments of DOT_PRODUCT must be rank-1 arrays')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(a, lid)
        call prepare(b, lid)
        call locate(a)
        call emit_conforms(base)
        init = emit(OP_NOP, 0, 0, 0, 0, 0, at_line, at_col)
        call loop_open(leaves(base + 1), lid, lp)
        x = gen_expr(a)
        y = gen_expr(b)
        call locate(a)
        if (x%ty == TY_L .and. y%ty == TY_L) then
            acc = temp(TY_L)
            j1 = emit(OP_JMPF, 0, x%slot, 0, 0, 0, at_line, at_col)
            j2 = emit(OP_JMPF, 0, y%slot, 0, 0, 0, at_line, at_col)
            z = logical_const(.true.)
            pc = emit(OP_MOVL, acc%slot, z%slot, 0, 0, 0, at_line, at_col)
            call patch_target(j1, prog%nc + 1)
            call patch_target(j2, prog%nc + 1)
            z = logical_const(.false.)
        else
            if (.not. is_numeric(x%ty) .or. .not. is_numeric(y%ty)) &
                call error('the arguments of DOT_PRODUCT must both be numeric or both LOGICAL')
            if (is_complex(x%ty)) then
                p = temp(x%ty)
                pc = emit(OP_ZCONJG, p%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
                x = p
            end if
            p = arith_vals(OP_MUL, x, y)
            acc = temp(p%ty)
            pc = emit(arith_code(OP_ADD, p%ty), acc%slot, acc%slot, p%slot, 0, kind_of(p%ty), at_line, at_col)
            if (is_int(p%ty)) then
                z = constant_int(0_i8, p%ty)
            else
                z = constant_real(0.0_dp, p%ty)
            end if
        end if
        call loop_close(lp)
        call set_instr(init, mov_op(acc%ty), acc%slot, z%slot, 0, 0, 0)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
    end function gen_dot_product

    function identity(ty, v) result(c)
        integer, intent(in) :: ty, v
        type(val_t) :: c
        if (is_int(ty)) then
            c = constant_int(int(v, i8), ty)
        else
            c = constant_real(real(v, dp), ty)
        end if
    end function identity

    ! MERGE(a, fill, mask) for array a (already evaluated) and constant fill.
    recursive function masked_values(a, mask, fill) result(r)
        type(val_t), intent(in) :: a, fill
        integer, intent(in) :: mask
        type(val_t) :: r
        integer :: e, na, nf, ida, idf
        nhidden = nhidden + 1
        ida = add_symbol('$a'//int_str(int(nhidden, i8)), a%ty, 0, .false.)
        syms(ida)%rank = prog%arrays(a%slot)%rank
        syms(ida)%arr = a%slot
        idf = add_symbol('$f'//int_str(int(nhidden, i8)), fill%ty, fill%slot, .true.)
        na = new_node(N_NAME, at_line, at_col)
        nodes(na)%name = syms(ida)%name
        nf = new_node(N_NAME, at_line, at_col)
        nodes(nf)%name = syms(idf)%name
        e = new_node(N_CALL, at_line, at_col)
        nodes(e)%name = 'merge'
        call add_kid(e, na)
        call add_kid(e, nf)
        call add_kid(e, mask)
        r = gen_array(e, TY_NONE)
    end function masked_values

    ! PACK: the elements of array where mask is true, then (with vector) the
    ! rest of vector.
    recursive function gen_pack(n, src, mask, vector) result(av)
        integer, intent(in) :: n, src, mask, vector
        type(val_t) :: av
        integer :: lid, base, t, pc, j, saved_loop, saved_idx
        type(loop_t) :: lp
        type(val_t) :: m, e, vv
        call locate(n)
        if (rank_of(src) == 0) call error('the ARRAY argument of PACK must be an array')
        if (rank_of(mask) > 0 .and. rank_of(mask) /= rank_of(src)) &
            call error('the MASK argument of PACK must conform to its ARRAY argument')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(src, lid)
        call prepare(mask, lid)
        call locate(n)
        call emit_conforms(base)
        t = new_temp_array(1, TY_NONE)
        pc = emit(OP_ACON_BEGIN, t, 0, 0, 0, 0, at_line, at_col)
        call loop_open(leaves(base + 1), lid, lp)
        m = gen_expr(mask)
        call locate(n)
        if (m%ty /= TY_L) call error('the MASK argument of PACK must be LOGICAL')
        j = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        e = gen_expr(src)
        call locate(n)
        pc = emit(OP_ACON_PUSH, t, e%slot, 0, 0, 0, at_line, at_col)
        call patch_target(j, prog%nc + 1)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
        pc = emit(OP_ACON_END, t, 0, 0, 0, 0, at_line, at_col)
        call set_array_type(t, e%ty)
        if (vector /= 0) then
            if (rank_of(vector) /= 1) call error('the VECTOR argument of PACK must be a rank-1 array')
            vv = gen_array(vector, e%ty)
            call locate(n)
            pc = emit(OP_ACON_PAD, t, vv%slot, 0, 0, 0, at_line, at_col)
        end if
        av = val_t(t, e%ty)
    end function gen_pack

    ! UNPACK: an array of the shape of mask, taking the next element of
    ! vector where mask is true and the element of field elsewhere.
    recursive function gen_unpack(n, vector, mask, field) result(av)
        integer, intent(in) :: n, vector, mask, field
        type(val_t) :: av
        integer :: lid, base, t, pc, jf, jend, saved_loop, saved_idx, kslot, kidx, i
        type(loop_t) :: lp
        type(val_t) :: vec, mk, mm, x, f, one
        call locate(n)
        if (rank_of(vector) /= 1) call error('the VECTOR argument of UNPACK must be a rank-1 array')
        if (rank_of(mask) == 0) call error('the MASK argument of UNPACK must be an array')
        vec = gen_array(vector, TY_NONE)
        mk = gen_array(mask, TY_NONE)
        call locate(n)
        if (mk%ty /= TY_L) call error('the MASK argument of UNPACK must be LOGICAL')
        if (rank_of(field) > 0 .and. rank_of(field) /= rank_of(mask)) &
            call error('the FIELD argument of UNPACK must conform to its MASK argument')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(field, lid)
        call locate(n)
        do i = base + 1, nleaves
            pc = emit(OP_CONFORM, 0, mk%slot, leaves(i), 0, 0, at_line, at_col)
        end do
        t = new_temp_array(rank_of(mask), vec%ty)
        pc = emit(OP_SHAPE_LIKE, t, mk%slot, 0, 0, 0, at_line, at_col)
        ! k counts the vector elements used, from 1.
        kslot = new_slot(BANK_INT, '', .false.)
        one = constant_int(1_i8, TY_I8)
        pc = emit(OP_MOVI, kslot, one%slot, 0, 0, 0, at_line, at_col)
        call loop_open(mk%slot, lid, lp)
        mm = temp(TY_L)
        pc = emit(OP_ALOAD, mm%slot, mk%slot, cur_idx, 0, 0, at_line, at_col)
        jf = emit(OP_JMPF, 0, mm%slot, 0, 0, 0, at_line, at_col)
        kidx = new_slot(BANK_INT, '', .false.)
        pc = emit(OP_SUBSCRIPT, kidx, vec%slot, kslot, 1, 0, at_line, at_col)
        x = temp(vec%ty)
        pc = emit(OP_ALOAD, x%slot, vec%slot, kidx, 0, 0, at_line, at_col)
        pc = emit(OP_ASTORE, 0, t, cur_idx, x%slot, 0, at_line, at_col)
        pc = emit(OP_IADD, kslot, kslot, one%slot, 0, 8, at_line, at_col)
        jend = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        call patch_target(jf, prog%nc + 1)
        f = gen_expr(field)
        call locate(n)
        call check_assignable(f%ty, vec%ty, 'UNPACK')
        f = convert(f, vec%ty)
        pc = emit(OP_ASTORE, 0, t, cur_idx, f%slot, 0, at_line, at_col)
        call patch_target(jend, prog%nc + 1)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
        av = val_t(t, vec%ty)
    end function gen_unpack

    ! SPREAD of a scalar: a rank-1 array of ncopies copies.
    recursive function spread_scalar(n, source, dimn, ncopies) result(av)
        integer, intent(in) :: n, source, dimn, ncopies
        type(val_t) :: av
        integer :: t, pc, test, body, next
        type(val_t) :: v, nc, one, trips, cnt
        v = gen_expr(source)
        nc = gen_expr(ncopies)
        call locate(n)
        if (.not. is_int(nc%ty)) call error('the NCOPIES argument of SPREAD must be INTEGER')
        if (const_int(dimn) /= 1) call error('DIM must be 1 for SPREAD of a scalar')
        call locate(n)
        nc = convert(nc, TY_I8)
        t = new_temp_array(1, v%ty)
        pc = emit(OP_ACON_BEGIN, t, 0, 0, 0, 0, at_line, at_col)
        one = constant_int(1_i8, TY_I8)
        trips = temp(TY_I8)
        cnt = temp(TY_I8)
        pc = emit(OP_DO_TRIP, trips%slot, one%slot, nc%slot, one%slot, 8, at_line, at_col)
        pc = emit(OP_MOVI, cnt%slot, one%slot, 0, 0, 0, at_line, at_col)
        test = emit(OP_DO_TEST, 0, trips%slot, 0, 0, 0, at_line, at_col)
        body = prog%nc + 1
        pc = emit(OP_ACON_PUSH, t, v%slot, 0, 0, 0, at_line, at_col)
        next = emit(OP_DO_NEXT, body, trips%slot, cnt%slot, one%slot, 8, at_line, at_col)
        call patch_target(test, prog%nc + 1)
        pc = emit(OP_ACON_END, t, 0, 0, 0, 0, at_line, at_col)
        av = val_t(t, v%ty)
    end function spread_scalar

    ! Array intrinsics whose result is an array.
    recursive function gen_array_intrinsic_array(n) result(av)
        integer, intent(in) :: n
        type(val_t) :: av
        integer :: actual(6), pc, a, t, which, rt, first, ct, id
        type(val_t) :: src, dv, bi, x, y, shp
        character(:), allocatable :: name
        name = nodes(n)%name
        call array_args(n, actual)
        call locate(n)
        select case (name)
        case ('lbound', 'ubound', 'shape')
            if (name == 'shape') then
                if (actual(2) /= 0) call error('KIND= is not supported yet for SHAPE')
            else if (actual(3) /= 0) then
                call error('KIND= is not supported yet for '//upper(name))
            end if
            if (rank_of(actual(1)) == 0) call error('the argument of '//upper(name)//' must be an array')
            if (nodes(actual(1))%kind == N_NAME) then
                id = named(actual(1))
                if (syms(id)%ty == TY_DT) id = proxy_leaf(id)
                a = syms(id)%arr
            else
                src = gen_array(actual(1), TY_NONE)
                a = src%slot
            end if
            select case (name)
            case ('lbound'); which = B_LBOUND
            case ('ubound'); which = B_UBOUND
            case default; which = B_SHAPE
            end select
            call locate(n)
            t = new_temp_array(1, TY_I4)
            pc = emit(OP_BOUNDS_ARRAY, t, a, 0, which, 0, at_line, at_col)
            av = val_t(t, TY_I4)
        case ('sum', 'product', 'maxval', 'minval', 'count', 'any', 'all')
            if (name == 'count' .and. actual(3) /= 0) call error('KIND= is not supported yet for COUNT')
            src = gen_array(actual(1), TY_NONE)
            call locate(n)
            if (name /= 'count' .and. actual(3) /= 0) then
                ! Masked-out elements become the identity of the reduction.
                if (.not. is_numeric(src%ty)) &
                    call error('the argument of '//upper(name)//' must be numeric, not '//type_name(src%ty))
                select case (name)
                case ('sum'); src = masked_values(src, actual(3), identity(src%ty, 0))
                case ('product'); src = masked_values(src, actual(3), identity(src%ty, 1))
                case ('maxval'); src = masked_values(src, actual(3), extreme(src%ty, .true.))
                case default; src = masked_values(src, actual(3), extreme(src%ty, .false.))
                end select
                call locate(n)
            end if
            select case (name)
            case ('sum', 'product', 'maxval', 'minval')
                if (.not. is_numeric(src%ty)) &
                    call error('the argument of '//upper(name)//' must be numeric, not '//type_name(src%ty))
                rt = src%ty
            case ('count')
                if (src%ty /= TY_L) call error('the argument of COUNT must be LOGICAL')
                rt = TY_I4
            case default
                if (src%ty /= TY_L) call error('the argument of '//upper(name)//' must be LOGICAL')
                rt = TY_L
            end select
            select case (name)
            case ('sum'); which = R_SUM
            case ('product'); which = R_PRODUCT
            case ('maxval'); which = R_MAXVAL
            case ('minval'); which = R_MINVAL
            case ('count'); which = R_COUNT
            case ('any'); which = R_ANY
            case default; which = R_ALL
            end select
            dv = gen_expr(actual(2))
            call locate(n)
            if (.not. is_int(dv%ty)) call error('DIM must be INTEGER')
            t = new_temp_array(rank_of(actual(1)) - 1, rt)
            pc = emit(OP_REDUCE_DIM, t, src%slot, dv%slot, which, 0, at_line, at_col)
            av = val_t(t, rt)
        case ('maxloc', 'minloc', 'findloc')
            if (name == 'findloc') then
                if (actual(3) /= 0) call error('DIM= for FINDLOC is only supported for rank-1 arrays')
                if (actual(5) /= 0) call error('KIND= is not supported yet for FINDLOC')
                call gen_location(name, actual(1), actual(4), bi, first, actual(2), actual(6))
            else
                if (actual(2) /= 0) call error('DIM= for '//upper(name)//' is only supported for rank-1 arrays')
                if (actual(4) /= 0) call error('KIND= is not supported yet for '//upper(name))
                call gen_location(name, actual(1), actual(3), bi, first, back_node=actual(5))
            end if
            call locate(n)
            t = new_temp_array(1, TY_I4)
            pc = emit(OP_LIN_TO_SUB, t, bi%slot, first, 0, 0, at_line, at_col)
            av = val_t(t, TY_I4)
        case ('matmul')
            x = gen_array(actual(1), TY_NONE)
            y = gen_array(actual(2), TY_NONE)
            call locate(n)
            if (x%ty == TY_L .or. y%ty == TY_L) call error('MATMUL of LOGICAL arrays is not supported yet')
            ct = common_type(x%ty, y%ty)
            if (x%ty /= ct) x = convert_array(x, ct)
            if (y%ty /= ct) y = convert_array(y, ct)
            t = new_temp_array(rank_of(n), ct)
            pc = emit(OP_MATMUL, t, x%slot, y%slot, 0, 0, at_line, at_col)
            av = val_t(t, ct)
        case ('pack')
            av = gen_pack(n, actual(1), actual(2), actual(3))
        case ('unpack')
            av = gen_unpack(n, actual(1), actual(2), actual(3))
        case ('spread')
            if (rank_of(actual(1)) == 0) then
                av = spread_scalar(n, actual(1), actual(2), actual(3))
            else
                src = gen_array(actual(1), TY_NONE)
                dv = gen_expr(actual(2))
                y = gen_expr(actual(3))
                call locate(n)
                if (.not. is_int(dv%ty) .or. .not. is_int(y%ty)) call error('DIM and NCOPIES of SPREAD must be INTEGER')
                t = new_temp_array(rank_of(actual(1)) + 1, src%ty)
                pc = emit(OP_SPREAD, t, src%slot, dv%slot, y%slot, 0, at_line, at_col)
                av = val_t(t, src%ty)
            end if
        case ('cshift', 'eoshift')
            if (rank_of(actual(1)) == 0) call error('the ARRAY argument of '//upper(name)//' must be an array')
            if (rank_of(actual(2)) > 0) call error('an array SHIFT for '//upper(name)//' is not supported yet')
            src = gen_array(actual(1), TY_NONE)
            y = gen_expr(actual(2))
            call locate(n)
            if (.not. is_int(y%ty)) call error('the SHIFT argument of '//upper(name)//' must be INTEGER')
            which = 0
            a = 0
            if (name == 'cshift') then
                if (actual(3) /= 0) then
                    dv = gen_expr(actual(3))
                    which = dv%slot
                end if
            else
                if (actual(4) /= 0) then
                    dv = gen_expr(actual(4))
                    which = dv%slot
                end if
                if (actual(3) /= 0) then
                    if (rank_of(actual(3)) > 0) call error('an array BOUNDARY for EOSHIFT is not supported yet')
                    x = gen_expr(actual(3))
                    call locate(n)
                    if ((x%ty == TY_STR) .neqv. (src%ty == TY_STR) .or. (x%ty == TY_L) .neqv. (src%ty == TY_L)) &
                        call error('the BOUNDARY argument of EOSHIFT must have the type of its ARRAY argument')
                    x = convert(x, src%ty)
                    a = x%slot
                end if
            end if
            call locate(n)
            t = new_temp_array(rank_of(actual(1)), src%ty)
            pc = emit(merge(OP_CSHIFT, OP_EOSHIFT, name == 'cshift'), t, src%slot, y%slot, which, a, at_line, at_col)
            av = val_t(t, src%ty)
        case ('transpose')
            if (rank_of(actual(1)) /= 2) call error('the argument of TRANSPOSE must be a rank-2 array')
            src = gen_array(actual(1), TY_NONE)
            call locate(n)
            t = new_temp_array(2, src%ty)
            pc = emit(OP_TRANSPOSE, t, src%slot, 0, 0, 0, at_line, at_col)
            av = val_t(t, src%ty)
        case ('reshape')
            if (actual(3) /= 0 .or. actual(4) /= 0) call error('the PAD and ORDER arguments of RESHAPE are not supported yet')
            if (rank_of(actual(1)) == 0) call error('the SOURCE argument of RESHAPE must be an array')
            if (rank_of(actual(2)) /= 1) call error('the SHAPE argument of RESHAPE must be a rank-1 array')
            src = gen_array(actual(1), TY_NONE)
            shp = gen_array(actual(2), TY_NONE)
            call locate(n)
            if (.not. is_int(shp%ty)) call error('the SHAPE argument of RESHAPE must be INTEGER')
            t = new_temp_array(rank_of(n), src%ty)
            pc = emit(OP_RESHAPE, t, src%slot, shp%slot, 0, 0, at_line, at_col)
            av = val_t(t, src%ty)
        case default
            call error('internal error: '//upper(name)//' has a scalar result')
        end select
    end function gen_array_intrinsic_array

    ! ------------------------------------------------------------ intrinsic functions
    recursive function gen_call(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        character(:), allocatable :: name
        integer :: nargs, i, a, kind_node, pc, op, f, k, t, id
        integer :: args(16)
        type(val_t) :: x, y

        name = nodes(n)%name
        id = lookup(name)
        if (id > 0) call error('"'//name//'" is a scalar variable, not an array or a function')
        if (is_char_intrinsic(name)) then
            v = gen_char_intrinsic(n)
            return
        end if
        if (name == 'merge') then
            v = gen_merge(n)
            return
        end if
        if (name == 'associated') then
            v = gen_associated(n)
            return
        end if
        if (name == 'null') call error('null() can only be the target of => or a pointer initializer')
        if (name == 'is_iostat_end' .or. name == 'is_iostat_eor') then
            if (nkids(n) /= 1) call error(upper(name)//' requires 1 argument')
            a = kid(n, 1)
            if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
            if (rank_of(a) > 0) call error_at(a, 'array arguments of '//upper(name)//' are not supported yet')
            x = gen_expr(a)
            if (.not. is_int(x%ty)) call error_at(a, 'the argument of '//upper(name)//' must be INTEGER')
            y = constant_int(merge(-1_i8, -2_i8, name == 'is_iostat_end'), TY_I8)
            v = temp(TY_L)
            pc = emit(OP_IEQ, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
            return
        end if
        if (name == 'present') then
            if (nkids(n) /= 1) call error('PRESENT requires 1 argument')
            a = kid(n, 1)
            if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
            if (nodes(a)%kind /= N_NAME) call error_at(a, 'the argument of PRESENT must be an OPTIONAL dummy argument')
            id = lookup(nodes(a)%name)
            if (id == 0) call error_at(a, 'the argument of PRESENT must be an OPTIONAL dummy argument')
            if (syms(id)%pres == 0) call error_at(a, '"'//nodes(a)%name//'" is not an OPTIONAL dummy argument')
            v = val_t(syms(id)%pres, TY_L)
            return
        end if

        ! Separate positional arguments from the KIND= keyword.
        nargs = 0
        kind_node = 0
        do i = 1, nkids(n)
            a = kid(n, i)
            if (nodes(a)%kind == N_KWARG) then
                select case (nodes(a)%name)
                case ('kind')
                    kind_node = nodes(a)%a
                case ('p', 'r')
                    ! P= and R= are read directly by SELECTED_REAL_KIND.
                    if (name /= 'selected_real_kind') call error_at(a, 'keyword argument '// &
                        upper(nodes(a)%name)//'= is not supported for '//upper(name))
                case default
                    call error_at(a, 'keyword argument '//upper(nodes(a)%name)//'= is not supported for '//upper(name))
                end select
            else
                if (kind_node /= 0) call error_at(a, 'a positional argument cannot follow a keyword argument')
                if (nargs == size(args)) call error('too many arguments')
                nargs = nargs + 1
                args(nargs) = a
            end if
        end do
        call locate(n)
        ! The KIND argument may also be given by position.
        select case (name)
        case ('int', 'nint', 'floor', 'ceiling', 'real', 'aint', 'anint')
            if (nargs == 2 .and. kind_node == 0) then
                kind_node = args(2)
                nargs = 1
            end if
        case ('cmplx')
            if (nargs == 3 .and. kind_node == 0) then
                kind_node = args(3)
                nargs = 2
            end if
        end select

        select case (name)
        case ('abs')
            call want_args(1)
            x = numeric_arg(1)
            if (is_complex(x%ty)) then
                v = temp(real_type(kind_of(x%ty)))
                pc = emit(OP_ZABS, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            else
                v = temp(x%ty)
                pc = emit(merge(OP_IABS, OP_RABS, is_int(x%ty)), v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            end if

        case ('aimag', 'dimag')
            call want_args(1)
            x = complex_arg(1)
            if (name == 'dimag' .and. x%ty /= TY_C8) call error('the argument of DIMAG must be COMPLEX(8)')
            v = temp(real_type(kind_of(x%ty)))
            pc = emit(OP_ZIMAG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)

        case ('conjg', 'dconjg')
            call want_args(1)
            x = complex_arg(1)
            if (name == 'dconjg' .and. x%ty /= TY_C8) call error('the argument of DCONJG must be COMPLEX(8)')
            v = temp(x%ty)
            pc = emit(OP_ZCONJG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)

        case ('cmplx', 'dcmplx')
            ! The default kind, not that of the arguments, unless KIND= is given.
            if (nargs < 1 .or. nargs > 2) call error(upper(name)//' requires 1 or 2 arguments')
            k = 4
            if (name == 'dcmplx') then
                if (kind_node /= 0) call error('KIND= is not valid for DCMPLX')
                k = 8
            end if
            if (kind_node /= 0) k = supported_kind('COMPLEX')
            x = numeric_arg(1)
            if (nargs == 2) then
                y = numeric_arg(2)
                if (is_complex(x%ty) .or. is_complex(y%ty)) &
                    call error('with two arguments, the arguments of '//upper(name)//' must be INTEGER or REAL')
                x = convert(x, real_type(k))
                y = convert(y, real_type(k))
                v = temp(complex_type(k))
                pc = emit(OP_ZCMPLX, v%slot, x%slot, y%slot, 0, k, at_line, at_col)
            else
                v = convert(x, complex_type(k))
            end if

        case ('sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'asin', 'acos', 'sinh', 'cosh', 'tanh', &
              'aint', 'anint', 'atan')
            if (name == 'atan' .and. nargs == 2) then
                v = real_pair(OP_RATAN2)
            else if (is_complex(arg_type(args(1))) .and. name /= 'log10' .and. name /= 'aint' .and. &
                     name /= 'anint') then
                call want_args(1)
                if (kind_node /= 0) call error('KIND= is not valid for '//upper(name))
                x = complex_arg(1)
                select case (name)
                case ('sqrt'); f = F_SQRT
                case ('exp'); f = F_EXP
                case ('log'); f = F_LOG
                case ('sin'); f = F_SIN
                case ('cos'); f = F_COS
                case ('tan'); f = F_TAN
                case ('asin'); f = F_ASIN
                case ('acos'); f = F_ACOS
                case ('atan'); f = F_ATAN
                case ('sinh'); f = F_SINH
                case ('cosh'); f = F_COSH
                case default; f = F_TANH
                end select
                v = temp(x%ty)
                pc = emit(OP_ZFUNC, v%slot, x%slot, 0, f, kind_of(x%ty), at_line, at_col)
            else
                call want_args(1)
                if (kind_node /= 0 .and. name /= 'aint' .and. name /= 'anint') &
                    call error('KIND= is not valid for '//upper(name))
                x = real_arg(1)
                select case (name)
                case ('sqrt'); f = F_SQRT
                case ('exp'); f = F_EXP
                case ('log'); f = F_LOG
                case ('log10'); f = F_LOG10
                case ('sin'); f = F_SIN
                case ('cos'); f = F_COS
                case ('tan'); f = F_TAN
                case ('asin'); f = F_ASIN
                case ('acos'); f = F_ACOS
                case ('atan'); f = F_ATAN
                case ('sinh'); f = F_SINH
                case ('cosh'); f = F_COSH
                case ('tanh'); f = F_TANH
                case ('aint'); f = F_AINT
                case default; f = F_ANINT
                end select
                t = x%ty
                if (kind_node /= 0) t = real_type(supported_kind('REAL'))
                v = temp(t)
                pc = emit(OP_RFUNC, v%slot, x%slot, 0, f, kind_of(x%ty), at_line, at_col)
                if (t /= x%ty) v = convert(v, t)
            end if

        case ('atan2')
            v = real_pair(OP_RATAN2)

        case ('mod', 'modulo', 'sign', 'dim')
            if (name == 'dim') call error('DIM is not supported yet')
            call want_args(2)
            x = numeric_arg(1)
            y = numeric_arg(2)
            if (is_complex(x%ty) .or. is_complex(y%ty)) &
                call error('the arguments of '//upper(name)//' cannot be COMPLEX')
            if (is_int(x%ty) .neqv. is_int(y%ty)) &
                call error('the arguments of '//upper(name)//' must have the same type')
            t = common_type(x%ty, y%ty)
            if (is_real(t) .and. x%ty /= y%ty) call error('the arguments of '//upper(name)//' must have the same kind')
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            select case (name)
            case ('mod'); op = merge(OP_IMOD, OP_RMOD, is_int(t))
            case ('modulo'); op = merge(OP_IMODULO, OP_RMODULO, is_int(t))
            case default; op = merge(OP_ISIGN, OP_RSIGN, is_int(t))
            end select
            pc = emit(op, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)

        case ('min', 'max')
            if (nargs < 2) call error(upper(name)//' requires at least two arguments')
            v = numeric_arg(1)
            if (is_complex(v%ty)) call error('the arguments of '//upper(name)//' cannot be COMPLEX')
            do i = 2, nargs
                y = numeric_arg(i)
                if (y%ty /= v%ty) call error('the arguments of '//upper(name)//' must have the same type and kind')
                x = v
                v = temp(x%ty)
                if (name == 'min') then
                    op = merge(OP_IMIN, OP_RMIN, is_int(x%ty))
                else
                    op = merge(OP_IMAX, OP_RMAX, is_int(x%ty))
                end if
                pc = emit(op, v%slot, x%slot, y%slot, 0, kind_of(x%ty), at_line, at_col)
            end do

        case ('int', 'nint', 'floor', 'ceiling')
            call want_args(1)
            k = 4
            if (kind_node /= 0) k = supported_kind('INTEGER')
            x = numeric_arg(1)
            if (name /= 'int' .and. .not. is_real(x%ty)) call error('the argument of '//upper(name)//' must be REAL')
            if (is_complex(x%ty)) then
                y = temp(real_type(kind_of(x%ty)))
                pc = emit(OP_ZREAL, y%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
                x = y
            end if
            if (is_int(x%ty)) then
                v = convert(x, int_type(k))
            else
                select case (name)
                case ('int'); op = OP_CVT_R_I
                case ('nint'); op = OP_NINT
                case ('floor'); op = OP_FLOOR
                case default; op = OP_CEILING
                end select
                v = temp(int_type(k))
                pc = emit(op, v%slot, x%slot, 0, 0, k, at_line, at_col)
            end if

        case ('real', 'dble', 'float', 'sngl')
            call want_args(1)
            if (name == 'dble') then
                k = 8
            else
                k = 4
            end if
            if (kind_node /= 0) then
                if (name /= 'real') call error('KIND= is not valid for '//upper(name))
                k = supported_kind('REAL')
            end if
            x = numeric_arg(1)
            if (is_complex(x%ty) .and. name == 'real' .and. kind_node == 0) k = kind_of(x%ty)
            v = convert(x, real_type(k))

        case ('huge', 'tiny', 'epsilon', 'kind', 'digits', 'precision', 'range', 'radix', 'bit_size')
            call want_args(1)
            t = arg_type(args(1))
            v = inquiry(name, t)

        case ('selected_int_kind')
            call want_args(1)
            if (int_arg_const(1) <= 9) then
                v = constant_int(4_i8, TY_I4)
            else if (int_arg_const(1) <= 18) then
                v = constant_int(8_i8, TY_I4)
            else
                v = constant_int(-1_i8, TY_I4)
            end if

        case ('selected_real_kind')
            v = selected_real_kind_value()

        case default
            if (len(private_hint(name)) > 0) call error('unknown function "'//name//'"'//private_hint(name))
            call error('unknown function "'//name//'"; a function from a module needs a USE statement')
        end select

    contains

        subroutine want_args(count)
            integer, intent(in) :: count
            if (nargs /= count) call error(upper(name)//' requires '//int_str(int(count, i8))//' argument'// &
                                           trim(merge('s', ' ', count /= 1)))
        end subroutine want_args

        recursive function numeric_arg(i) result(r)
            integer, intent(in) :: i
            type(val_t) :: r
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_numeric(r%ty)) &
                call error('the arguments of '//upper(name)//' must be numeric, not '//type_name(r%ty))
        end function numeric_arg

        recursive function complex_arg(i) result(r)
            integer, intent(in) :: i
            type(val_t) :: r
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_complex(r%ty)) &
                call error('the argument of '//upper(name)//' must be COMPLEX, not '//type_name(r%ty))
        end function complex_arg

        recursive function real_arg(i) result(r)
            integer, intent(in) :: i
            type(val_t) :: r
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_real(r%ty)) &
                call error('the argument of '//upper(name)//' must be REAL, not '//type_name(r%ty))
        end function real_arg

        recursive function real_pair(code) result(r)
            integer, intent(in) :: code
            type(val_t) :: r, p, q
            integer :: ipc
            call want_args(2)
            p = real_arg(1)
            q = real_arg(2)
            if (p%ty /= q%ty) call error('the arguments of '//upper(name)//' must have the same kind')
            r = temp(p%ty)
            ipc = emit(code, r%slot, p%slot, q%slot, 0, kind_of(p%ty), at_line, at_col)
        end function real_pair

        integer function supported_kind(what) result(kk)
            character(*), intent(in) :: what
            kk = int(const_int(kind_node))
            call locate(n)
            if (kk /= 4 .and. kk /= 8) &
                call error(what//' kind '//int_str(int(kk, i8))//' is not supported (use 4 or 8)')
        end function supported_kind

        integer(i8) function int_arg_const(i)
            integer, intent(in) :: i
            int_arg_const = const_int(args(i))
            call locate(n)
        end function int_arg_const

        function selected_real_kind_value() result(r)
            type(val_t) :: r
            integer(i8) :: prec, rng
            integer :: j, ak
            prec = 0
            rng = 0
            if (nargs > 2) call error('SELECTED_REAL_KIND accepts at most P and R')
            if (nargs >= 1) prec = const_int(args(1))
            if (nargs == 2) rng = const_int(args(2))
            do j = 1, nkids(n)
                ak = kid(n, j)
                if (nodes(ak)%kind == N_KWARG) then
                    select case (nodes(ak)%name)
                    case ('p'); prec = const_int(nodes(ak)%a)
                    case ('r'); rng = const_int(nodes(ak)%a)
                    end select
                end if
            end do
            call locate(n)
            if (prec <= 6 .and. rng <= 37) then
                r = constant_int(4_i8, TY_I4)
            else if (prec <= 15 .and. rng <= 307) then
                r = constant_int(8_i8, TY_I4)
            else if (prec > 15 .and. rng > 307) then
                r = constant_int(-3_i8, TY_I4)
            else if (prec > 15) then
                r = constant_int(-1_i8, TY_I4)
            else
                r = constant_int(-2_i8, TY_I4)
            end if
        end function selected_real_kind_value

    end function gen_call

    ! MERGE(tsource, fsource, mask): both values are evaluated, then one is chosen.
    recursive function gen_merge(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        integer :: actual(3), pc, j
        type(val_t) :: x, y, m
        call match_args(n, [character(7) :: 'tsource', 'fsource', 'mask'], actual)
        call locate(n)
        if (any(actual == 0)) call error('MERGE requires the TSOURCE, FSOURCE and MASK arguments')
        x = gen_expr(actual(1))
        y = gen_expr(actual(2))
        m = gen_expr(actual(3))
        call locate(n)
        if (m%ty /= TY_L) call error('the MASK argument of MERGE must be LOGICAL, not '//type_name(m%ty))
        if (x%ty /= y%ty) call error('the TSOURCE and FSOURCE arguments of MERGE must have the same type and kind, not '// &
                                     type_name(x%ty)//' and '//type_name(y%ty))
        v = temp(x%ty)
        pc = emit(mov_op(v%ty), v%slot, y%slot, 0, 0, 0, at_line, at_col)
        j = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        pc = emit(mov_op(v%ty), v%slot, x%slot, 0, 0, 0, at_line, at_col)
        call patch_target(j, prog%nc + 1)
    end function gen_merge

    logical function is_char_intrinsic(name)
        character(*), intent(in) :: name
        select case (name)
        case ('len', 'len_trim', 'trim', 'adjustl', 'adjustr', 'index', 'scan', 'verify', 'repeat', 'achar', &
              'char', 'iachar', 'ichar', 'lge', 'lgt', 'lle', 'llt', 'new_line')
            is_char_intrinsic = .true.
        case default
            is_char_intrinsic = .false.
        end select
    end function is_char_intrinsic

    recursive function gen_char_intrinsic(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        character(len=9) :: d(4)
        integer :: actual(4), nd, f, pc, i, back
        type(val_t) :: x, y, b
        character(:), allocatable :: name
        name = nodes(n)%name
        d = ''
        select case (name)
        case ('len', 'len_trim'); d(1:2) = [character(9) :: 'string', 'kind']; nd = 2
        case ('trim', 'adjustl', 'adjustr'); d(1) = 'string'; nd = 1
        case ('index'); d = [character(9) :: 'string', 'substring', 'back', 'kind']; nd = 4
        case ('scan', 'verify'); d = [character(9) :: 'string', 'set', 'back', 'kind']; nd = 4
        case ('repeat'); d(1:2) = [character(9) :: 'string', 'ncopies']; nd = 2
        case ('achar', 'char'); d(1:2) = [character(9) :: 'i', 'kind']; nd = 2
        case ('iachar', 'ichar'); d(1:2) = [character(9) :: 'c', 'kind']; nd = 2
        case ('new_line'); d(1) = 'a'; nd = 1
        case default; d(1:2) = [character(9) :: 'string_a', 'string_b']; nd = 2
        end select
        actual = 0
        call match_args(n, d(1:nd), actual(1:nd))
        call locate(n)
        if (actual(1) == 0) call error(upper(name)//' requires the '//upper(trim(d(1)))//' argument')
        do i = 1, nd
            if (trim(d(i)) == 'kind' .and. actual(i) /= 0) call error('KIND= is not supported yet for '//upper(name))
        end do
        ! LEN of an array is the length of its elements.
        if (name == 'len' .and. rank_of(actual(1)) > 0) then
            if (nodes(actual(1))%kind == N_NAME) then
                x = val_t(syms(named(actual(1)))%arr, syms(named(actual(1)))%ty)
            else
                x = gen_array(actual(1), TY_NONE)
            end if
            call locate(n)
            if (x%ty /= TY_STR) call error('the argument of LEN must be CHARACTER, not '//type_name(x%ty))
            v = temp(TY_I4)
            pc = emit(OP_ALEN, v%slot, x%slot, 0, 0, 0, at_line, at_col)
            return
        end if
        if (.not. is_elemental(name)) then
            do i = 1, nd
                if (actual(i) /= 0) then
                    if (rank_of(actual(i)) > 0) call error_at(actual(i), 'the argument of '//upper(name)// &
                                                              ' must be a scalar')
                end if
            end do
        end if
        x = gen_expr(actual(1))
        call locate(n)
        select case (name)
        case ('achar', 'char')
            if (.not. is_int(x%ty)) call error('the argument of '//upper(name)//' must be INTEGER, not '// &
                                               type_name(x%ty))
            v = temp(TY_STR)
            pc = emit(OP_CFUNC, v%slot, x%slot, 0, merge(CF_ACHAR, CF_CHAR, name == 'achar'), 0, at_line, at_col)
            return
        case ('new_line')
            if (x%ty /= TY_STR) call error('the argument of NEW_LINE must be CHARACTER')
            v = val_t(new_slot(BANK_CHAR, '', .true., sval=achar(10)), TY_STR)
            return
        end select
        if (x%ty /= TY_STR) call error('the '//upper(trim(d(1)))//' argument of '//upper(name)// &
                                       ' must be CHARACTER, not '//type_name(x%ty))
        y = val_t(0, TY_NONE)
        if (nd >= 2 .and. actual(2) /= 0 .and. trim(d(2)) /= 'kind') then
            y = gen_expr(actual(2))
            call locate(n)
        end if
        back = 0
        if (nd >= 3) then
            if (actual(3) /= 0) then
                b = gen_expr(actual(3))
                call locate(n)
                if (b%ty /= TY_L) call error('the BACK argument of '//upper(name)//' must be LOGICAL')
                back = b%slot
            end if
        end if
        select case (name)
        case ('len'); f = CF_LEN
        case ('len_trim'); f = CF_LEN_TRIM
        case ('trim'); f = CF_TRIM
        case ('adjustl'); f = CF_ADJUSTL
        case ('adjustr'); f = CF_ADJUSTR
        case ('index'); f = CF_INDEX
        case ('scan'); f = CF_SCAN
        case ('verify'); f = CF_VERIFY
        case ('repeat'); f = CF_REPEAT
        case ('iachar', 'ichar'); f = CF_IACHAR
        case ('lge'); f = CF_LGE
        case ('lgt'); f = CF_LGT
        case ('lle'); f = CF_LLE
        case default; f = CF_LLT
        end select
        select case (f)
        case (CF_INDEX, CF_SCAN, CF_VERIFY, CF_LGE, CF_LGT, CF_LLE, CF_LLT)
            if (y%ty == TY_NONE) call error(upper(name)//' requires the '//upper(trim(d(2)))//' argument')
            if (y%ty /= TY_STR) call error('the arguments of '//upper(name)//' must be CHARACTER')
        case (CF_REPEAT)
            if (y%ty == TY_NONE) call error('REPEAT requires the NCOPIES argument')
            if (.not. is_int(y%ty)) call error('the NCOPIES argument of REPEAT must be INTEGER')
        end select
        select case (f)
        case (CF_TRIM, CF_ADJUSTL, CF_ADJUSTR, CF_REPEAT); v = temp(TY_STR)
        case (CF_LGE, CF_LGT, CF_LLE, CF_LLT); v = temp(TY_L)
        case default; v = temp(TY_I4)
        end select
        pc = emit(OP_CFUNC, v%slot, x%slot, y%slot, f, back, at_line, at_col)
    end function gen_char_intrinsic

    ! Type of an expression without keeping its code (for inquiry functions,
    ! whose argument is not evaluated and may be a variable even in a constant
    ! expression).
    ! The type of expression a, scalar or array, without keeping its code.
    recursive integer function value_type(a) result(t)
        integer, intent(in) :: a
        integer :: saved
        logical :: saved_mode
        type(val_t) :: v
        if (rank_of(a) == 0) then
            t = arg_type(a)
            return
        end if
        saved = prog%nc
        saved_mode = const_mode
        v = gen_array(a, TY_NONE)
        call truncate_code(saved)
        const_mode = saved_mode
        t = v%ty
    end function value_type

    integer function arg_type(a) result(t)
        integer, intent(in) :: a
        integer :: saved, id
        logical :: saved_mode
        type(val_t) :: v
        if (nodes(a)%kind == N_NAME) then
            id = variable(nodes(a)%name)
            t = syms(id)%ty
            return
        end if
        saved = prog%nc
        saved_mode = const_mode
        v = gen_expr(a)
        call truncate_code(saved)
        const_mode = saved_mode
        t = v%ty
    end function arg_type

    recursive function inquiry(name, t) result(v)
        character(*), intent(in) :: name
        integer, intent(in) :: t
        type(val_t) :: v
        if (name == 'kind') then
            if (t == TY_STR) then
                v = constant_int(1_i8, TY_I4)
            else
                v = constant_int(int(kind_of(t), i8), TY_I4)
            end if
            return
        end if
        if (.not. is_numeric(t)) call error('the argument of '//upper(name)//' must be numeric')
        if (is_complex(t)) then
            if (name /= 'precision' .and. name /= 'range' .and. name /= 'radix') &
                call error('the argument of '//upper(name)//' cannot be COMPLEX')
            v = inquiry(name, real_type(kind_of(t)))
            return
        end if
        select case (name)
        case ('huge')
            select case (t)
            case (TY_I4); v = constant_int(int(huge(1_i4), i8), TY_I4)
            case (TY_I8); v = constant_int(huge(1_i8), TY_I8)
            case (TY_R4); v = constant_real(real(huge(1.0_sp), dp), TY_R4)
            case default; v = constant_real(huge(1.0_dp), TY_R8)
            end select
        case ('tiny', 'epsilon')
            if (.not. is_real(t)) call error('the argument of '//upper(name)//' must be REAL')
            if (name == 'tiny') then
                v = constant_real(merge(real(tiny(1.0_sp), dp), tiny(1.0_dp), t == TY_R4), t)
            else
                v = constant_real(merge(real(epsilon(1.0_sp), dp), epsilon(1.0_dp), t == TY_R4), t)
            end if
        case ('digits')
            select case (t)
            case (TY_I4); v = constant_int(int(digits(1_i4), i8), TY_I4)
            case (TY_I8); v = constant_int(int(digits(1_i8), i8), TY_I4)
            case (TY_R4); v = constant_int(int(digits(1.0_sp), i8), TY_I4)
            case default; v = constant_int(int(digits(1.0_dp), i8), TY_I4)
            end select
        case ('precision')
            if (.not. is_real(t)) call error('the argument of PRECISION must be REAL')
            v = constant_int(merge(int(precision(1.0_sp), i8), int(precision(1.0_dp), i8), t == TY_R4), TY_I4)
        case ('range')
            select case (t)
            case (TY_I4); v = constant_int(int(range(1_i4), i8), TY_I4)
            case (TY_I8); v = constant_int(int(range(1_i8), i8), TY_I4)
            case (TY_R4); v = constant_int(int(range(1.0_sp), i8), TY_I4)
            case default; v = constant_int(int(range(1.0_dp), i8), TY_I4)
            end select
        case ('radix')
            v = constant_int(2_i8, TY_I4)
        case default
            if (.not. is_int(t)) call error('the argument of BIT_SIZE must be INTEGER')
            v = constant_int(int(8*kind_of(t), i8), int_type(kind_of(t)))
        end select
    end function inquiry

end module sf_compiler
