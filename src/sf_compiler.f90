! SPDX-License-Identifier: MIT
!> Semantic analysis and bytecode generation.
!>
!> Every expression is compiled to instructions whose result lands in a typed
!> slot. Constant expressions (PARAMETER values, initializers, kind selectors)
!> are compiled the same way, executed immediately on the VM and then
!> discarded, so compile-time and run-time arithmetic cannot disagree.
!>
!> Array expressions are scalarized. An elemental expression such as
!> 2*x + sqrt(y) becomes one loop over a linear element index whose body is the
!> ordinary scalar code for one element. Before the loop, "leaves" that are not
!> elemental (array sections, constructors, transformational intrinsics) are
!> evaluated into temporary arrays, and scalar subexpressions are evaluated
!> once. All leaves then have the same shape and contiguous element order, so
!> the loop index addresses each of them directly. Reductions such as SUM use
!> the same loop with an accumulator, so they reuse the scalar operations and
!> their checks.
!>
!> Functions are PURE or ELEMENTAL, live in modules and take INTENT(IN)
!> arguments; subroutines may also have INTENT(OUT) and INTENT(INOUT)
!> arguments, which are copied back after the call (or, for whole arrays,
!> share the caller's storage). Procedures are not recursive, so each has fixed storage for
!> its arguments, result and locals, like FORTRAN 77. A call copies scalar
!> arguments into the function's argument slots, lets array arguments share the
!> caller's storage, jumps to the function, and copies the scalar result or
!> takes over the array result. Locals are undefined again on every entry.
!> Function signatures are collected before any body is compiled, so functions
!> may call each other in any order; recursion is reported at compile time.
module sf_compiler
    use sf_base
    use sf_std, only: std_level, intrinsic_year, STANDARD_FUNCTIONS, std_require, std_intrinsic, std_extension, &
                      std_deleted, std_obsolescent, std_format, &
                      gnu_replacement
    use sf_gnu, only: gnu_standard_form, gnu_bitwise, gnu_function
    use sf_ast
    use sf_bytecode
    use sf_vm, only: vm_run, ib, rb, lb, cb, zb, arrs
    use sf_format, only: format_t, parse_format
    use sf_source_info
    implicit none
    private
    public :: compile_program, skip_unreached, implicit_typing, complex_as_real, allow_undefined, repl_skip_line, repl_storage, repl_module_listing, add_native_module, native_probe, &
              native_external, name_t, probe_name, probe_decl

    !> The REPL's LET and CONST (its step mode "type"): the associate name
    !> probe_name of an ASSOCIATE the program ends with gets the type of its
    !> selector, which probe_decl gives as the start of a declaration (type,
    !> kind, attributes; then "|" and the rank). Empty if not found.
    character(:), allocatable :: probe_name, probe_decl

    !> Implicit typing is off unless --implicit-typing is given: every scope
    !> starts as if it said IMPLICIT NONE.
    logical :: implicit_typing = .false.
    !> `--complex-as-real`: a COMPLEX array passed to a REAL dummy array of its
    !> kind (explicit-shape or assumed-size) as twice as many REALs, real
    !> and imaginary parts in turn, and a REAL one to a COMPLEX dummy as half
    !> as many COMPLEX values, as old programs pass them (Numerical Recipes'
    !> realft, four1, fourn): converted into a temporary, and back after the
    !> call.
    logical :: complex_as_real = .false.

    !> `--allow-undefined`: a CALL of a subroutine no file defines compiles as a
    !> call of an external procedure that the program using the code supplies
    !> (a library's callback by name, as asa113's CRSWAP); reaching it at run
    !> time is an error. Without it the call is an error, as at link time.
    logical :: allow_undefined = .false.

    !> --native-probe (the REPL's background builds): whether the program's
    !> native modules can stand in for interpreted code with nothing lost; a
    !> procedure sfort cannot call natively, one with SAVE variables (which
    !> the library, outside the REPL's kept values, would hold) and a module
    !> with variables (of which the library would have its own copy) are
    !> errors rather than run-time ones.
    logical :: native_probe = .false.

    !> `--reached-only`: the external procedures that no unit reached from
    !> the main program, the modules and BLOCK DATA refers to by name are
    !> not compiled (reachable_units), as nothing can call them; most of the
    !> time of compiling a large library of which a program uses a few
    !> procedures goes to the others. An error in one is then not reported,
    !> as a compiler would, which is why it is not the default.
    logical :: skip_unreached = .false.

    integer, parameter :: TY_NONE = 0, TY_I4 = 1, TY_I8 = 2, TY_R4 = 3, TY_R8 = 4, TY_L = 5, TY_STR = 6, &
                          TY_DT = 7, TY_C4 = 8, TY_C8 = 9
    !> LOGICAL of kinds 1, 2 and 8 (TY_L is LOGICAL(4)): stored as LOGICAL(4)
    !> is, the kind mattering to KIND, STORAGE_SIZE, TRANSFER, unformatted
    !> records and the matching of arguments.
    integer, parameter :: TY_L1 = 10, TY_L2 = 11, TY_L8 = 12
    !> INTEGER of kinds 1 and 2 (TY_I4 is INTEGER(4)): stored as the other
    !> INTEGER kinds are, the kind giving the range of values (overflow,
    !> HUGE), the bits of the bit functions and the I/O widths.
    integer, parameter :: TY_I1 = 13, TY_I2 = 14
    !> REAL(16): its values are held in the COMPLEX bank (and COMPLEX
    !> arrays), 16 bytes each, as the bits of the host's real(16), so that
    !> storage, copies, arrays and TRANSFER need nothing new; its operations
    !> are OP_QUAD (see sf_bytecode), which the host computes in real(16).
    integer, parameter :: TY_R16 = 15
    !> COMPLEX(16): its values are held in the CHARACTER bank (and CHARACTER
    !> arrays of length 32), 32 bytes each, as the bits of the host's
    !> complex(16), so that storage, copies, arrays and TRANSFER need nothing
    !> new; its operations are OP_CQUAD (see sf_bytecode), computed in
    !> complex(16).
    integer, parameter :: TY_C16 = 16
    !> The largest TY_ code of an intrinsic type.
    integer, parameter :: TY_LAST_INTRINSIC = TY_C16
    !> An enumeration type (F2023) is the type TY_ENUM0 + its number; its values
    !> are INTEGER(4) ordinals, from 1.
    integer, parameter :: TY_ENUM0 = 100
    !> An IS_CONTIGUOUS call (its ival) whose argument is a component of an
    !> array of structures, which is not contiguous.
    integer, parameter :: IS_CONTIG_NO = -71
    !> Where a BOZ literal constant may appear, for error messages.
    character(*), parameter :: BOZ_PLACES = 'a BOZ literal constant can only be a DATA value, the value '// &
        'assigned to or initializing an INTEGER or REAL entity, an item of an INTEGER or REAL array '// &
        'constructor, or an argument of INT, REAL, DBLE, CMPLX, IAND, IOR, IEOR, BGE, BGT, BLE, BLT, DSHIFTL, '// &
        'DSHIFTR or MERGE_BITS'

    type :: val_t
        integer :: slot = 0, ty = TY_NONE
    end type val_t

    !> A symbol: a variable, constant, procedure or type name, in its scope.
    !>
    !> Besides the program's own names, the compiler makes symbols whose
    !> names contain "$" or "%", which no Fortran name can, so they never
    !> clash with the program's:
    !>
    !> - `x%a%b`: a component of a structure variable x. A derived-type
    !>   variable is split into these leaves, one variable per component
    !>   path (`add_component`, `make_leaf`); x itself holds no storage.
    !> - `$heap#dt`: the heap of the CLASS objects of type dt (a structure
    !>   array, one element per object), with `$tid#dt`, the dynamic type
    !>   of each object (for a root type).
    !> - `name$h`: the handle of CLASS (or POINTER to derived type) object
    !>   name: its element number in its type's heap. A reference to a
    !>   component through it is an N_CALL named `$heap#dt%comp` whose first
    !>   kid is the handle.
    !> - `name$pv`: the value of dummy procedure name (a procedure number).
    !> - `name$v`: a VALUE array dummy as passed; name is the procedure's
    !>   own copy.
    !> - `$o_name`: in DO CONCURRENT with LOCAL_INIT, the outer variable
    !>   name, whose value initializes the local one.
    !> - `$winN(...)`, `$woN`: windows, array views bound for one statement
    !>   to the storage of an ALLOCATABLE component of an element (a box);
    !>   see DESIGN.md, Derived types.
    !> - `$fsN`, with `$fsN$sp` and `$fsN$g`: a stack of objects waiting to
    !>   be finalized, its top and its guard (`make_finalizer`).
    !> - `$ifcN`: an interface made from the arguments of a call through a
    !>   dummy procedure with an implicit interface (`implicit_call`).
    !> - `$empty`: the one component of a derived type with none, so every
    !>   type has storage.
    !> - Syntax-tree names that are not symbols: `$elem` (an element of an
    !>   array given by vector subscripts), `$nil` (.NIL. in a conditional
    !>   argument), and `$ieee_...`, `$mvbits` and the like (intrinsics the
    !>   parser or compiler renames).
    !> - Other names `$` + letters + a number (`$kN`, `$aN`, `$sN`, `$ixN`,
    !>   `$tokN`, `$stN`, `$lcN`, `$kaN`, `$fN`, `$gN`, `$pinitN`):
    !>   temporaries of one construct, numbered by `nhidden`; the procedure
    !>   that makes each says what it holds.
    type :: sym_t
        character(:), allocatable :: name
        integer :: ty = TY_NONE, slot = 0, scope = 0
        !> A leaf of an array of structures that is an ALLOCATABLE array of
        !> each element: its array holds box numbers (INTEGER, of the shape of
        !> the structures), each box an array of box_rank, box_ty, box_clen.
        logical :: ragged = .false.
        integer :: box_rank = 0, box_ty = 0, box_clen = -1
        !> (Each box an ALLOCATABLE scalar component: one element, rank 1.)
        logical :: box_scalar = .false.
        !> (Each box a deferred-length CHARACTER scalar component of the
        !> elements of an array component: its elements keep their own lengths.)
        logical :: box_own = .false.
        !> (Each box the CLASS(*) values of a CLASS(*) component of the
        !> elements of an array component.)
        logical :: box_any = .false.
        !> (Each box the handles of an ALLOCATABLE array component of the
        !> type's own type, ptr_dt of its windows.)
        integer :: box_ptr_dt = 0
        !> (Each box the handles of a CLASS or POINTER component of derived
        !> type of the elements of an array component, ptr_dt of its windows,
        !> CLASS when box_class.)
        integer :: box_hdt = 0
        logical :: box_class = .false.
        !> An ALLOCATABLE array component of a type's own type: handles of
        !> objects it owns (ptr_dt), not pointers.
        logical :: own_handles = .false.
        !> A parameterized derived type (as written, not an instance): its
        !> TYPE definition, and the scope it is defined in.
        integer :: pdt_node = 0, pdt_scope = 0
        !> An assumed-rank dummy array, x(..) (or RANK DEFAULT's name for it).
        logical :: assumed_rank = .false.
        !> A window (on the box of one element, which win_idx, a reference to
        !> that element of ragged array win_h, gives); bound for each
        !> statement that uses it.
        integer :: win_h = 0, win_idx = 0
        logical :: is_param = .false.
        !> A CONTIGUOUS pointer, which cannot point to a section with strides.
        logical :: contiguous = .false.
        !> The name of an enumeration type: its number.
        integer :: enum = 0
        !> An ALLOCATABLE scalar of intrinsic type: an ALLOCATABLE array of one
        !> element (rank 1), each use of which becomes a use of that element.
        logical :: alloc_scalar = .false.
        !> A procedure or operator of the intrinsic module IEEE_ARITHMETIC:
        !> its number in IEEE_NAMES.
        integer :: ieee = 0
        !> An assumed-shape dummy (not CONTIGUOUS): it may be a section with strides.
        logical :: assumed_shape = .false.
        logical :: active_do = .false.
        !> `Arrays`: rank > 0, arr = array number.
        integer :: rank = 0, arr = 0
        !> A name of another object's storage, made by EQUIVALENCE; an object
        !> of a COMMON block.
        logical :: in_equiv = .false., in_common = .false.
        !> A local of a procedure typed implicitly (made by its first use), which
        !> -finit-... sets on entry (implicit_entry_init).
        logical :: implicit_local = .false.
        !> An object of a sequenced COMMON block (seqblks): the block, and the
        !> offset of its first storage unit in it.
        integer :: seq_blk = 0
        integer(i8) :: seq_off = 0
        !> An array laid over another by EQUIVALENCE: the array whose storage
        !> it is, and the offset of its first element there (DATA for it
        !> gives values to that storage).
        integer :: eq_arr = 0
        integer(i8) :: eq_off = 0
        logical :: is_alloc = .false.
        !> Implied-DO variable of an array constructor (a construct entity).
        logical :: is_implied = .false.
        !> A function (index into procs), or an INTENT(IN) dummy argument.
        integer :: proc = 0
        logical :: intent_in = .false.
        !> An OPTIONAL dummy argument: the logical slot telling whether it is present.
        integer :: pres = 0
        !> The handle (p$h) of a pointer to a derived type without a heap: the
        !> rank-1 array of the type whose elements it points to (the handle is
        !> the subscript), 0 while it has not pointed to one.
        integer :: alias_of = 0
        !> A rank-1 array of constant bounds: its size (for RESHAPE's SHAPE),
        !> also when it is allocated on entry; -1 otherwise.
        integer :: const_size = -1
        !> An array declared with a shape (an N_SHAPE): it, for COMMON.
        integer :: decl_shape = 0
        !> A name typed in its unit that stays an intrinsic function, hiding
        !> an external procedure of that name: lookup does not find it.
        logical :: intrinsic_name = .false.
        !> A CHARACTER scalar of deferred length (len=:), which takes the length
        !> of each value assigned; otherwise values are padded or truncated.
        logical :: cdeferred = .false.
        !> A CHARACTER array whose elements keep lengths of their own: a
        !> deferred-length scalar component of an array of structures (not
        !> fitted to one length, as elements of a deferred-length array are).
        logical :: own_lengths = .false.
        !> A variable of derived type dt (ty = TY_DT), or the name of a type.
        integer :: dt = 0
        !> A NAMELIST group: its N_ARGLIST of objects, and the scope their
        !> names are looked up in.
        integer :: nml = 0, nml_scope = 0
        !> A coarray: its coshape (an N_SHAPE; see N_ENTITY), or 0.
        integer :: coshape = 0
        logical :: is_type = .false.
        !> An external procedure with an explicit interface (block) in this scope.
        logical :: iface = .false.
        !> An associate name for an expression (or an unchangeable variable).
        logical :: assoc_value = .false.
        !> A generic name (index into generics), possibly also a specific one.
        integer :: gen = 0
        !> Use associated from two modules as different entities: an error
        !> only where it is referenced (F2018 14.2.2).
        logical :: ambiguous = .false.
        !> A POINTER (a scalar one is held as an array of one element, and its
        !> uses are rewritten to that element), and a TARGET.
        logical :: is_pointer = .false., ptr_scalar = .false., is_target = .false.
        !> A scalar TARGET dummy, held as a scalar pointer to its actual
        !> argument: not a pointer to the program (=>, NULLIFY, ASSOCIATED).
        logical :: target_dummy = .false.
        !> A CHARACTER dummy whose length is not deferred, CHARACTER(*) or
        !> CHARACTER(n): its length is its actual argument's (also when ALLOCATE
        !> gives it new storage).
        logical :: len_given = .false.
        !> An array of pointers to a derived type: each leaf is a POINTER array.
        logical :: ptr_leaves = .false.
        !> A pointer to derived type ptr_dt: the pointer itself (ty = TY_DT, its
        !> slot the handle), or a handle (INTEGER leaf of a pointer component).
        integer :: ptr_dt = 0
        !> A polymorphic (CLASS) entity, which is a handle too; is_any for
        !> CLASS(*), whose value is its dynamic type * ANY_SHIFT + its object.
        logical :: is_class = .false., is_any = .false.
        !> A procedure dummy or pointer: the slot with the number of the
        !> procedure (0 for none); proc is the procedure giving its interface.
        integer :: pslot = 0
        !> The leaf of a procedure pointer component: its entry in the table of
        !> their interfaces.
        integer :: ppc_iface = 0
        !> A module variable (global); PROTECTED in its module, or an imported
        !> PROTECTED variable (which cannot be changed here).
        logical :: is_global = .false., protected_decl = .false., is_protected = .false.
        !> In a module: access given by an attribute (1 public, 2 private,
        !> 0 none), and the result once the module is complete.
        integer :: access = 0
        logical :: is_private = .false.
    end type sym_t

    type :: name_t
        character(:), allocatable :: s
    end type name_t

    !> INTENT of a dummy argument (0 for none).
    integer, parameter :: INTENT_IN = 1, INTENT_OUT = 2, INTENT_INOUT = 3

    !> A procedure (subroutine or function): its dummy arguments and result.
    !> dstore and rstore are a slot for a scalar or an array number for an
    !> array. Arrays d...(nd) describe the dummies after expansion (a
    !> derived-type dummy becomes one dummy per leaf, named `x%leaf`); arrays
    !> o...(ono) the dummies as declared.
    type :: proc_t
        !> The procedure's name, and its result variable's ('' for a subroutine).
        character(:), allocatable :: name, rname
        !> Its N_FUNCTION node, and the scope of its name.
        integer :: node = 0, scope = 0
        logical :: elemental = .false., is_sub = .false., pure = .true.
        !> SIMPLE (F2023): pure, calling only simple procedures, and using
        !> no variables of its host or a module.
        logical :: simple = .false.
        !> Dummies (expanded): count, names, TY_ codes, ranks, storage
        !> (slot or array number), INTENT_ codes (0 for none).
        integer :: nd = 0
        type(name_t), allocatable :: dname(:)
        integer, allocatable :: dty(:), drank(:), dstore(:), dintent(:)
        !> OPTIONAL dummies, and the slot each one's presence is passed in.
        logical, allocatable :: dopt(:)
        integer, allocatable :: dpres(:)
        !> The result: TY_ code, rank, storage (slot or array number), and
        !> the N_SHAPE of an explicit-shape array result (else 0).
        integer :: rty = 0, rrank = 0, rstore = 0, rshape = 0
        !> Dummies as declared (a derived-type dummy is expanded above into one
        !> dummy per leaf): names, types (0 or a derived type), ranks, intents,
        !> and the first expanded dummy of each.
        integer :: ono = 0
        type(name_t), allocatable :: oname(:)
        ! Dummies with the VALUE attribute, as declared: INTENT(IN) to callers
        ! (each gets a copy), but the procedure may change its copy.
        type(name_t), allocatable :: value_names(:)
        ! Dummies with the CONTIGUOUS attribute.
        type(name_t), allocatable :: contig_names(:)
        integer, allocatable :: odt(:), orank(:), ointent(:), ofirst(:)
        !> A dummy (as declared) that is an array of pointers to a derived type.
        logical, allocatable :: opointer(:)
        !> A derived-type result: its type and the storage of its leaves.
        integer :: rdt = 0
        integer, allocatable :: rl_store(:)
        !> Storage that callers use: arguments, presence flags and result. For a
        !> recursive procedure it is separate from the storage of the body
        !> (dstore, dpres, rstore, rl_store), which belongs to its frame.
        integer, allocatable :: xstore(:), xpres(:), xrl(:)
        integer :: xrstore = 0
        !> RECURSIVE, as declared or because it is on a cycle of calls with
        !> other procedures (found by Tarjan's algorithm): it has a frame.
        logical :: recursive = .false.
        !> A POINTER array result (of intrinsic type): compiled as an
        !> ALLOCATABLE one, whose storage p => f(...) takes over.
        logical :: rpointer = .false.
        !> A scalar POINTER result of intrinsic type (rpointer too, rrank 0):
        !> kept as a scalar pointer variable is, an array of rank 1 that
        !> points to one element (ptr_scalar); rptr_clen is the length of a
        !> CHARACTER one (-1 for len=:).
        logical :: rptr_scalar = .false.
        integer :: rptr_clen = 1
        !> A CLASS(*) scalar result, ALLOCATABLE or (rany_ptr) a POINTER: an
        !> INTEGER(8) value, as a CLASS(*) variable is (rty is TY_I8).
        logical :: rany = .false., rany_ptr = .false.
        !> A scalar POINTER result of derived type rptr_dt, TYPE or (rcls)
        !> CLASS: a handle into the type's heap, as a pointer variable has
        !> (rty is TY_I8).
        integer :: rptr_dt = 0
        logical :: rcls = .false.
        !> An ALLOCATABLE CLASS(t) scalar result: a handle, as rptr_dt and rcls
        !> say, but the object is the result's own: unallocated on entry, and
        !> freed after the statement that references the function.
        logical :: ralloc_cls = .false.
        !> Declared from an interface body (in a module) for an external
        !> procedure not declared yet: replaced by the procedure when it is
        !> (fix_forward_interfaces); missing, when the program lacks it.
        logical :: fwd_iface = .false., missing = .false.
        !> Its frame (`open_frame`): the slots and arrays saved and restored
        !> around a recursive call; 0 when not recursive.
        integer :: frame = 0
        !> Dummies that are ALLOCATABLE arrays, and deferred-length CHARACTER.
        logical, allocatable :: dalloc(:), ddefer(:)
        !> POINTER dummies (a scalar one is held as an array of one element).
        logical, allocatable :: dpointer(:), dptr_scalar(:)
        !> ALLOCATABLE scalar dummies of intrinsic type: arrays of one element.
        logical, allocatable :: dalloc_scalar(:)
        !> CHARACTER dummies whose length is not deferred, CHARACTER(*) or
        !> CHARACTER(n): their actual argument's.
        logical, allocatable :: dlen_given(:)
        !> An assumed-rank dummy array, x(..): its storage takes the rank of
        !> the actual argument (rank 0 for a scalar, passed in a temporary).
        logical, allocatable :: dassumed_rank(:)
        !> An array dummy with the TARGET attribute (not POINTER or
        !> ALLOCATABLE): a contiguous section, or for an assumed-rank one a
        !> scalar variable, passed to it is not copied but shared, so that
        !> pointers to the dummy (=>, C_LOC) point to the actual argument.
        logical, allocatable :: dtarget_arr(:)
        !> Pointers to derived type dptr_dt: the dummy is the handle; dcls for
        !> CLASS(t) dummies, which are handles as well.
        integer, allocatable :: dptr_dt(:)
        logical, allocatable :: dcls(:), dany(:)
        !> CLASS(*) POINTER scalar dummies: their value, like other CLASS(*)
        !> scalars (an ALLOCATABLE one is dalloc with rank 0).
        logical, allocatable :: dany_ptr(:)
        !> CLASS(*) TARGET scalar dummies (not POINTER or ALLOCATABLE): given a
        !> variable of intrinsic type, a view of it, so that pointers to the
        !> dummy point to the actual.
        logical, allocatable :: dany_target(:)
        !> Scalar TARGET dummies of intrinsic type: scalar pointers associated
        !> with the actual argument's own storage on entry, so that pointers
        !> to the dummy point to the actual (F2018 15.5.2.4).
        logical, allocatable :: dtarget(:)
        !> A dummy procedure: the procedure giving its interface (0 for other
        !> dummies), and whether it is a procedure pointer.
        integer, allocatable :: dproc(:)
        logical, allocatable :: dprocptr(:)
        !> The result type of a dummy procedure with an implicit interface
        !> (TY_NONE for a subroutine, or not known).
        integer, allocatable :: dprocty(:)
        !> The placeholder interface of dummy procedures with implicit
        !> interfaces; or one made from a call through such a dummy.
        logical :: implicit_iface = .false., made_iface = .false.
        !> Of an interface made from a call: the dummies given an array
        !> element, declared assumed-size, which may be a scalar or an array
        !> of the procedure called (sequence association).
        logical, allocatable :: dseq(:)
        !> Dummies as declared that are CLASS(t).
        logical, allocatable :: oclass(:)
        !> Explicit-shape or assumed-size dummy arrays: the N_SHAPE (else 0).
        integer, allocatable :: dshape(:)
        !> Assumed-shape dummy arrays with a lower bound that is not constant,
        !> as a(k:): the N_SHAPE (else 0).
        integer, allocatable :: dlo_shape(:)
        !> An abstract interface (no body).
        logical :: abstract_iface = .false.
        !> The scope of the body, and for an internal procedure its host (0 for
        !> the main program).
        integer :: body_scope = 0, host = -1
        !> A CHARACTER result: deferred length, or a length expression
        !> evaluated on entry (0 when the length is constant).
        logical :: rcdeferred = .false.
        integer :: rlen_node = 0
        !> An ALLOCATABLE (or POINTER) result.
        logical :: ralloc = .false.
        !> An ALLOCATABLE scalar result of intrinsic type: inside the function an
        !> array of one element (ralloc_arr), whose element is returned.
        logical :: ralloc_scalar = .false.
        integer :: ralloc_arr = 0
        !> The address of its first instruction (0 until compiled).
        integer :: entry = 0
        !> Calls emitted before the entry was known, to patch.
        integer, allocatable :: pending(:)
        integer :: npending = 0
    end type proc_t

    !> A leaf of a derived type: an intrinsic-type component, with nested
    !> types expanded; its dimensions are its own followed by those of the
    !> enclosing components.
    type :: leaf_t
        character(:), allocatable :: path
        integer :: ty = 0, clen = -1, rank = 0
        integer(i8) :: lo(MAX_RANK) = 1, ext(MAX_RANK) = 0
        !> A constant slot with the default value, or 0; for an array
        !> component given an array default, a static array of its values
        !> (init_arr), copied into each object's elements in turn.
        integer :: init_slot = 0, init_arr = 0
        !> An ALLOCATABLE array component, or a deferred-length CHARACTER one.
        logical :: alloc = .false., deferred = .false.
        !> `Ragged`: an ALLOCATABLE array component of the elements of an array
        !> component; its first box_rank dimensions are those of each element's
        !> array, the others those of the array component (ALLOCATABLE when
        !> alloc is).
        logical :: ragged = .false.
        integer :: box_rank = 0
        !> A POINTER component (a scalar one has rank 1, of one element).
        logical :: pointer = .false., ptr_scalar = .false.
        !> A POINTER component initialized with a target (=> t, F2008): the
        !> array of a hidden pointer of the type's scope associated with t,
        !> whose association each object's component takes; else 0.
        integer :: pinit_arr = 0
        !> An ALLOCATABLE scalar component of intrinsic type: an ALLOCATABLE
        !> array of one element (rank 1), like an ALLOCATABLE scalar variable.
        logical :: alloc_scalar = .false.
        !> A pointer to derived type ptr_dt (the leaf is its handle), CLASS or not;
        !> owned for an ALLOCATABLE component, which assignment copies deeply.
        integer :: ptr_dt = 0
        logical :: is_class = .false., owned = .false., is_any = .false.
        !> An ALLOCATABLE array component of the type's own type: an
        !> ALLOCATABLE array of handles (ptr_dt) of objects it owns.
        logical :: owned_arr = .false.
        !> A procedure pointer component: its entry in the table of their
        !> interfaces, and whether the object is not passed (NOPASS).
        integer :: pproc = 0
        logical :: nopass = .false.
    end type leaf_t

    !> A component of a derived type, as declared.
    type :: comp_t
        !> Its name, TY_ code, derived type (for TY_DT), rank, and its leaves
        !> in the type's leaves: nleaf of them, from leaf0.
        character(:), allocatable :: name
        integer :: ty = 0, dt = 0, rank = 0, leaf0 = 0, nleaf = 0
        !> `PRIVATE`: usable only in the module that defines the type.
        logical :: private = .false.
        !> An ALLOCATABLE array of a derived type: each of its leaves is an
        !> ALLOCATABLE array, and an object has a symbol for it (path%name).
        logical :: alloc = .false.
        !> A pointer to derived type ptr_dt (its one leaf is the handle).
        integer :: ptr_dt = 0
        integer(i8) :: lo(MAX_RANK) = 1, ext(MAX_RANK) = 0
    end type comp_t

    !> A type-bound procedure: the binding, the procedure's name (looked up in
    !> the scope of the type's definition), the PASS argument ('' for the first).
    type :: binding_t
        character(:), allocatable :: name, proc, pass_arg
        logical :: nopass = .false.
        !> Inherited from the parent type (until overridden), DEFERRED; scope
        !> is that of the type whose definition gave the procedure.
        logical :: inherited = .false., deferred = .false.
        integer :: scope = 0
    end type binding_t

    !> A GENERIC type-bound binding: the generic name (or operator) and the
    !> names of its specific bindings.
    type :: tgen_t
        character(:), allocatable :: name
        type(name_t), allocatable :: names(:)
    end type tgen_t

    !> A derived type: its components as declared, its leaves (see leaf_t),
    !> its type-bound procedures, and how its objects are stored.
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
        !> Objects allocated through pointers: a hidden array of this type
        !> (symbol heap, in scope) with heap_count objects (an INTEGER slot).
        integer :: heap = 0, heap_count = 0
        !> Type extension: the parent type (its component is comps(1)), the
        !> root of the hierarchy, and ABSTRACT.
        integer :: parent = 0, root = 0
        logical :: abstract = .false.
        !> Some scalar TARGET dummy of the type is passed as a handle (a type
        !> with array components that a pointer targets): variables of the
        !> main program and modules given to procedures are held in its heap.
        logical :: target_handles = .false.
        !> The root's heap: every leaf array of the hierarchy (which all grow
        !> together) and the dynamic type of each object.
        integer, allocatable :: cols(:)
        integer :: ncols = 0, tid_arr = 0
        ! FINAL subroutines (not inherited), the node naming them (for
        ! messages), and whether the type needs finalization (0 not known yet,
        ! 1 being found, 2 yes, 3 no).
        type(name_t), allocatable :: finals(:)
        integer :: fin_node = 0, fin_state = 0
        !> Finalization of an object nested in one of the same type (a
        !> recursive type) is compiled once, out of line: its entry, the slot
        !> of the handle passed to it, and how deep it is being expanded inline.
        integer :: fin_entry = 0, fin_g = 0, fin_busy = 0
        ! An instance of a parameterized derived type: its type parameters'
        ! names, values and types (for inquiries such as x%n).
        type(name_t), allocatable :: tpnames(:)
        integer(i8), allocatable :: tpvals(:)
        integer, allocatable :: tptys(:)
        !> Which parameters are assumed (*): an instance for dummy arguments,
        !> whose array components take their shapes, and CHARACTER ones
        !> their lengths, from the actual argument; the TYPE definition of a
        !> parameterized type's instances (to match a dummy's instance).
        logical, allocatable :: tpassumed(:)
        integer :: pdt_def = 0
    end type dtype_t

    !> A designator of derived type or of a leaf: the hidden variable's path,
    !> and per level (variable, component, component, ...) the node with its
    !> subscripts (0 for none) and its rank.
    type :: sref_t
        character(:), allocatable :: path
        !> The derived type designated, dt (0 for a leaf); nlev, the levels;
        !> base, the variable's symbol; leaf_ty, the last component's TY_ code;
        !> substring, for a CHARACTER component written p%name(i:j), the range
        !> node (and that level has no subscripts).
        integer :: dt = 0, nlev = 0, base = 0, leaf_ty = 0, substring = 0
        integer :: lev_node(16) = 0, lev_rank(16) = 0
    end type sref_t

    type :: module_t
        character(:), allocatable :: name
        integer :: scope = 0
    end type module_t

    !> Evaluated subscripts of an array reference. kind: 1 scalar (s1 = slot),
    !> 2 triplet (s1, s2, s3 = lower, upper, stride slots or 0), 3 vector
    !> subscript (s1 = array).
    type :: subs_t
        integer :: nd = 0
        integer :: kind(MAX_RANK) = 0, s1(MAX_RANK) = 0, s2(MAX_RANK) = 0, s3(MAX_RANK) = 0
    end type subs_t

    !> An element loop being generated (`loop_open`, `loop_close`): the slots
    !> of its index and count, the address of its OP_ALOOP_INIT and of the
    !> body's first instruction, and the enclosing loop's cur_loop and
    !> cur_idx, restored when it closes.
    type :: loop_t
        integer :: idx = 0, cnt = 0, init = 0, body = 0, saved_loop = 0, saved_idx = 0
    end type loop_t

    type :: scope_t
        integer :: parent = 0
        logical :: implicit_none = .false.
        !> Whether the source says IMPLICIT NONE (rather than sfort's default).
        logical :: none_stated = .false.
        !> IMPLICIT NONE (EXTERNAL): an external procedure must be declared
        !> (EXTERNAL, a type declaration or an interface) before it is called.
        logical :: external_none = .false.
        !> IMPLICIT statements (F77): the type of names beginning with each
        !> letter (0 for the default rule), and whether this scope gave it.
        integer :: imp(26) = 0
        logical :: imp_own(26) = .false.
    end type scope_t

    !> Enclosing DO constructs, for EXIT and CYCLE.
    type :: construct_t
        character(:), allocatable :: name
        integer :: exits(256) = 0, cycles(256) = 0
        integer :: nexit = 0, ncycle = 0
        !> A DO loop, or a BLOCK or ASSOCIATE construct (left only by a named EXIT).
        logical :: loop = .true.
    end type construct_t

    type(sym_t), allocatable :: syms(:)
    !> The index of syms by scope and name (see find_symbol): a hash table of
    !> chains of entries, each the number of a symbol. An entry whose symbol
    !> has since been renamed is skipped; symbols nsym_indexed+1..nsyms are
    !> not indexed yet.
    integer, allocatable :: sym_head(:), sym_ent(:), sym_next(:)
    integer :: nsym_ent = 0, nsym_indexed = 0
    integer :: nsyms = 0

    !> Instances of parameterized derived types made so far: the TYPE
    !> definition, the instance's name (with the parameter values) and type.
    integer, allocatable :: pdt_inst_node(:), pdt_inst_dt(:)
    type(name_t), allocatable :: pdt_inst_key(:)
    integer :: npdt_inst = 0
    !> Types that POINTER components name before their definition (a forward
    !> reference, which pointers may make): such a component's ptr_dt is -k
    !> until type fwd_names(k) is defined in scope fwd_scopes(k) (0 once it
    !> is); fwd_nodes(k) is the first declaration that names it.
    type(name_t), allocatable :: fwd_names(:)
    integer, allocatable :: fwd_scopes(:), fwd_nodes(:)
    integer :: nfwd = 0
    !> While an instance is compiled (in a scope of its own, where its type
    !> parameters are named constants): the scope its type is defined in, and
    !> its LEN parameters, which each object carries as a hidden INTEGER
    !> component "$name" (its value as the default, unless assumed).
    integer :: pdt_home = 0
    type(name_t), allocatable :: pdt_len_names(:)
    integer, allocatable :: pdt_len_tys(:)
    integer(i8), allocatable :: pdt_len_vals(:)
    logical, allocatable :: pdt_len_assumed(:)
    !> Declarations of local variables whose LEN parameters are known only at
    !> run time (their type is the instance with "*" for those): the
    !> declaration, and an N_ARGLIST of the parameters' value expressions.
    integer, allocatable :: pdt_rt_decl(:), pdt_rt_list(:)
    integer :: npdt_rt = 0
    !> Resolving the declarations of a procedure's dummy arguments (before its
    !> body, when cur_proc is not yet set).
    logical :: pdt_in_signature = .false.
    type(scope_t), allocatable :: scopes(:)
    integer :: nscopes = 0, cur_scope = 0
    type(construct_t), allocatable :: cstack(:)
    integer :: depth = 0
    logical :: const_mode = .false.
    !> The I/O statement being compiled is list-directed (format *), in which
    !> values of an enumeration type cannot be items (F2023).
    logical :: io_list_directed = .false.
    !> Source position of the statement or expression being compiled.
    integer :: at_line = 0, at_col = 0

    !> Element loop whose body is being generated (0 = none) and the slot of its
    !> linear index. Nodes prepared for that loop have prep_loop(n) == cur_loop:
    !> prep_kind 1 = scalar evaluated before the loop (prep_slot, prep_ty),
    !> 2 = array leaf (prep_slot = array number).
    integer :: cur_loop = 0, cur_idx = 0, nloops = 0
    integer, allocatable :: prep_loop(:), prep_kind(:), prep_slot(:), prep_ty(:)
    !> Leaves of the loops being prepared, as a stack of array numbers.
    integer, allocatable :: leaves(:)
    integer :: nleaves = 0

    type(proc_t), allocatable :: procs(:)
    integer :: nprocs = 0
    type(module_t), allocatable :: mods(:)
    integer :: nmods = 0
    !> Function being compiled (0 = the main program) and the scope of the
    !> current program unit, which receives implicitly typed variables.
    integer :: cur_proc = 0, unit_scope = 0
    !> The scope of the external procedures, the parent of every program unit's.
    integer :: ext_scope = 0

    !> Statement labels of the program unit being compiled, and GO TOs waiting
    !> for them. path is the nesting of blocks (gen_block calls) where the
    !> label or branch is: a branch may go only to its own block or an
    !> enclosing one.
    type :: label_t
        integer :: num = 0, pc = 0, depth = 0, line = 0, col = 0
        integer, allocatable :: path(:)
    end type label_t
    type(label_t), allocatable :: labels(:), branches(:)

    !> Generic interfaces: the specific procedures, by name until resolved in
    !> the generic's scope, then by procedure number.
    type :: generic_t
        character(:), allocatable :: name
        integer :: scope = 0, nspec = 0, line = 0, col = 0
        type(name_t), allocatable :: names(:)
        integer, allocatable :: pids(:)
        logical :: resolved = .false.
    end type generic_t
    type(generic_t), allocatable :: generics(:)
    integer :: ngenerics = 0
    !> GENERIC type-bound bindings anywhere (for operators and assignment).
    integer :: ntgens_total = 0

    !> Calls through dispatch tables: the declared type, the binding, the
    !> procedure of the declared type (whose arguments the call sets) and the
    !> index of the passed-object argument.
    type :: dispatch_t
        integer :: table = 0, dt = 0, base = 0, pass = 0
        integer :: obj = 0 !! For a NOPASS binding (pass 0): the object's node, whose dynamic type picks the procedure
        character(:), allocatable :: binding
    end type dispatch_t
    type(dispatch_t), allocatable :: dispatches(:)
    integer :: ndispatch = 0
    !> Stubs that call an overriding procedure for its base: base, override, pc.
    integer, allocatable :: stubs(:, :)
    integer :: nstubs = 0
    !> Structures copied into the heap for a CLASS dummy, to copy back after
    !> the call: the handle's symbol, the actual argument, its type, and
    !> whether to copy back.
    type :: copyback_t
        integer :: hsym = 0, actual = 0, dt = 0
        logical :: back = .false.
        !> For a CLASS(*) dummy: hsym holds the value, row the object.
        logical :: any = .false.
        integer :: row = 0
        !> For a CLASS array dummy: hsym is the array of handles.
        logical :: arr = .false.
        !> For a CLASS(*) dummy given an element of a CLASS(*) array (actual):
        !> copied back by its dynamic type, found when the program runs.
        logical :: any_elem = .false.
        !> The presence of an OPTIONAL actual, which is copied only when it
        !> is present (0: always present).
        integer :: pres = 0
    end type copyback_t
    type(copyback_t) :: copybacks(256)
    integer :: ncopyback = 0

    !> The types that hold intrinsic values in CLASS(*), by TY_ code.
    integer :: wrapper(0:TY_LAST_INTRINSIC) = 0
    !> `REPL`: the statements of the main program before this line are compiled
    !> but jumped over (they ran in earlier steps); 0 for none. The scope of
    !> the main program.
    integer :: repl_skip_line = 0, main_scope = 0
    !> (The node of the main program being compiled.)
    integer :: main_node = 0
    !> (The root of the program's tree: its units.)
    integer :: root_node = 0

    !> Native modules (see sf_native): the name of each, the source text of
    !> its library around the wrappers (the modules before it and its own text;
    !> its END MODULE line), and the wrappers written so far. native_cur is the
    !> library of the module whose procedures are being compiled, or 0.
    type :: native_mod_t
        character(:), allocatable :: name, head, tail, wrappers
        !> A module of a gfortran module file: the name of the module in the
        !> library's source (which uses the real one), the options for
        !> building it, and by procedure the name its wrapper calls.
        character(:), allocatable :: libmod, flags
        type(name_t), allocatable :: specs(:), calls(:)
        ! (Its wrappers, one by procedure (wpid), of which the library gets
        ! those of the procedures the program calls: a module such as
        ! stdlib's has thousands.)
        type(name_t), allocatable :: wtext(:)
        integer, allocatable :: wpid(:)
    end type native_mod_t
    type(native_mod_t), allocatable :: native_mods(:)
    integer :: native_cur = 0

    !> While set, an assignment to a CLASS(*) entity stores the value itself.
    logical :: raw_any = .false.
    !> Set while a structure is copied into a heap object for a CLASS dummy:
    !> its scalar components are copied with whether they are defined, not
    !> checked (an actual argument need not be defined).
    logical :: copy_undefined = .false.
    !> Calls through procedure dummies and pointers: the interface of each
    !> table, and the procedures that may be called through them.
    integer :: nptab = 0, nptarget = 0
    integer, allocatable :: ptab_iface(:), ptargets(:)
    !> The placeholder interface of dummy procedures with implicit interfaces,
    !> and the interfaces made from calls through them (by signature).
    integer :: implicit_pid = 0
    type(name_t), allocatable :: made_keys(:)
    integer, allocatable :: made_pids(:)
    ! The interfaces of procedure pointer components.
    type(name_t), allocatable :: ppc_names(:)
    integer, allocatable :: ppc_scopes(:), ppc_pids(:)

    !> Set for one assignment into an object (not a new allocation).
    logical :: into_object = .false.

    !> `Finalization`: whether any type has FINAL subroutines; the local
    !> variables to finalize on leaving (names, in order of declaration); the
    !> function results to finalize after the statement; nesting of BLOCKs;
    !> the user's assignment statement being compiled (its target is
    !> finalized first).
    integer :: nfinals_total = 0, nfinloc = 0, npend_fin = 0, fin_blocks = 0, fin_depth = 0
    type(name_t), allocatable :: finloc(:), pend_fin(:)
    integer, allocatable :: pend_fin_dt(:)
    !> Locals of the procedure being compiled held in a heap (heap_target),
    !> and their types: their objects are freed on return.
    type(name_t), allocatable :: heap_locals(:)
    integer, allocatable :: heap_locals_dt(:)
    integer :: nheap_locals = 0
    !> Explicit-shape dummy arrays of derived type, which are passed as
    !> assumed-shape ones: the procedure, the declared shape (node) and the
    !> dummy's name, whose extents are checked on entry.
    integer :: ndt_shape = 0
    !> Array constructors (nodes) with implied DOs over ALLOCATABLE components
    !> of elements of arrays of structures, to be built before their statements.
    !> The COMMON statements of the unit being compiled, applied at the end of
    !> its specification part; the storage of each COMMON object (by block
    !> and position): a slot, and its type.
    integer :: npend_common = 0
    integer, allocatable :: pend_commons(:)
    !> EQUIVALENCE statements of the unit being compiled, applied after its
    !> COMMON statements (so that a COMMON object's storage is known).
    integer :: npend_equiv = 0
    integer, allocatable :: pend_equivs(:)
    !> A COMMON block held as a sequence of storage units, because some unit
    !> lays an array over its objects with EQUIVALENCE (IVAR(1) over the
    !> block's scalars): its values are in one static array per type (arr,
    !> by type code), indexed by storage unit offset / the type's size, and
    !> its objects in each unit are names of elements or sections of those.
    !> Which type holds each range of units (lo, hi, ty), from every unit, so
    !> that storage is never read as another type.
    type seqblk_t
        character(:), allocatable :: name
        integer :: arr(0:31) = 0
        integer(i8), allocatable :: lo(:), hi(:)
        integer, allocatable :: ty(:)
    end type seqblk_t
    integer :: nseqblk = 0
    type(seqblk_t), allocatable :: seqblks(:)

    !> The nodes a walk of the syntax tree has seen (walk_begin, walk_seen,
    !> walk_end): one set of marks per walk in progress, as walks nest
    !> (changes_dummy follows calls into other procedures), each cleared at
    !> its end through the list of what it marked, so that a walk costs what
    !> it visits, not the size of the whole tree.
    type :: walk_marks_t
        logical, allocatable :: m(:)
        integer, allocatable :: set(:)
        integer :: nset = 0
    end type walk_marks_t
    type(walk_marks_t), allocatable :: walks(:)
    !> The walks in progress.
    integer :: nwalks = 0
    !> Pointers initialized with a target (p => t, F2008): their entity
    !> nodes and scopes. Those of modules are associated at the start of the
    !> main program; the others at the end of their unit's specification part
    !> (in a procedure, on its first call: they are SAVEd). pinit_done: done.
    integer, allocatable :: pinit_e(:), pinit_sc(:)
    logical, allocatable :: pinit_mod(:), pinit_done(:)
    integer :: npinit = 0
    !> POINTER components of variables whose type initializes them with a
    !> target: the component's array (pcomp_dst) is associated with the
    !> type's hidden pointer (pcomp_src) after that pointer is, with the
    !> pointers of pinit_e: those of module variables (pcomp_mod) at the
    !> start of the main program, the others at the end of the specification
    !> part of their unit (pcomp_unit, its scope).
    integer, allocatable :: pcomp_dst(:), pcomp_src(:), pcomp_unit(:)
    logical, allocatable :: pcomp_mod(:), pcomp_done(:)
    !> The names of the targets of => in the whole program, as |a|b|: a
    !> TARGET scalar of derived type named there, in a module or the main
    !> program, is held as an object of its type's heap (see heap_target).
    character(:), allocatable :: ptr_target_names
    !> The names that are whole targets of => (p => x, not p => x%c), as
    !> |a|b|: a TARGET dummy named there may be passed as a handle (see
    !> target_handle_dummy).
    character(:), allocatable :: whole_target_names
    !> TARGET module variables held in a heap: their names, scopes and
    !> types, their objects allocated at the start of the main program.
    type(name_t), allocatable :: htarget_names(:)
    integer, allocatable :: htarget_sc(:), htarget_dt(:)
    integer :: nhtarget = 0
    !> Whether the declaration being compiled is in a module's
    !> specification part.
    logical :: decl_in_module = .false.
    !> Defaults of procedure pointer components naming a procedure not yet
    !> declared (=> f): the name, the scope, the node and the component's
    !> interface; the default is -k, resolved after compiling (prog%pfwd).
    type(name_t), allocatable :: pfwd_names(:)
    integer, allocatable :: pfwd_sc(:), pfwd_node(:), pfwd_iface(:)
    integer :: npfwd = 0
    !> Finalization of CLASS(*) objects, by their dynamic types: each
    !> deallocation moves the value into slot anyfin_slot and calls the
    !> dispatcher (gen_any_finalizer), made once every unit is compiled, as
    !> types with FINAL subroutines may come later; anyfin_pcs are those
    !> calls, patched to its entry.
    integer :: anyfin_slot = 0, nanyfin = 0
    integer, allocatable :: anyfin_pcs(:)
    integer :: ncommon_obj = 0
    type(name_t), allocatable :: common_key(:)
    integer, allocatable :: common_slot(:), common_ty(:)
    integer :: nmarked_cons = 0
    integer, allocatable :: marked_cons(:)
    integer, allocatable :: dt_shape_pid(:), dt_shape_node(:)
    type(name_t), allocatable :: dt_shape_name(:)
    logical :: user_assign = .false., assign_user = .false.

    !> While set, scalar pointers are not rewritten to their element (in
    !> pointer assignment, NULLIFY, ASSOCIATED, ALLOCATE and DEALLOCATE).
    logical :: keep_pointers = .false.
    !> While compiling p => f(...) for a scalar POINTER result: the call gives
    !> the pointer (an array of rank 1), not its target's value.
    logical :: ptr_result_array = .false.
    !> Windows on boxes: whether the statement is being canonicalized (its
    !> windows are bound when it is compiled); the windows bound so far by the
    !> statements being compiled (and the slot of each one's element); a raw
    !> leaf_node, without windows.
    !> Set while the leaves of an array of pointers to a derived type are
    !> associated: the target's TARGET attribute was checked on the structure.
    logical :: leaf_ptr_assign = .false.
    logical :: canonicalizing = .false., raw_leaf = .false.
    integer, allocatable :: bound_win(:), bound_idx(:)
    integer :: nbound = 0, nwindows = 0
    !> The scope an interface body declared ahead of its external procedure
    !> sits in (a module's), whose names (an abstract interface, a kind) its
    !> declarations refer to; 0 otherwise (see forward_external).
    integer :: iface_host = 0
    integer :: nlabels = 0, nbranches = 0
    integer :: blk_stack(512), blk_depth = 0, blk_count = 0
    !> Calls between functions: caller, callee and the source position.
    integer, allocatable :: edges(:, :)
    integer :: nedges = 0
    integer :: env_scope = 0, ieee_scope = 0, cbind_scope = 0

    !> Statement functions (F77), f(x, y) = expr: the scope, the definition
    !> (an N_ASSIGN: a = f(dummies), b = expr), and the types of the result
    !> and of each dummy. A reference is expanded into the expression.
    type :: stmt_fn_t
        character(:), allocatable :: name
        integer :: scope = 0, def = 0, ty = 0
        integer, allocatable :: dty(:)
    end type stmt_fn_t
    type(stmt_fn_t), allocatable :: stmt_fns(:)
    !> (While the expression of statement function k is expanded, only those
    !> defined before it are: stmt_fn_limit = k - 1.)
    integer :: nstmt_fns = 0, stmt_fn_limit = huge(1)
    !> The procedures of ISO_C_BINDING (syms%ieee = -k), called through the
    !> hidden names '$c_sizeof', '$c_loc', ...; C_F_STRPOINTER (Fortran 2023)
    !> is not supported yet. (Its types C_PTR and C_FUNPTR are opaque types,
    !> cptr_eid and cfunptr_eid.)
    character(len=*), parameter :: CBIND_NAMES(*) = [character(len=16) :: 'c_sizeof', 'c_loc', 'c_f_pointer', &
        'c_associated', 'c_funloc', 'c_f_procpointer', 'c_f_strpointer']
    !> The enumerations of TYPE(C_PTR) and TYPE(C_FUNPTR): opaque values
    !> holding an address (C_PTR) or a procedure's number (C_FUNPTR), 0 for
    !> C_NULL_PTR and C_NULL_FUNPTR.
    integer :: cptr_eid = 0, cfunptr_eid = 0
    !> DO CONCURRENT constructs being compiled (their statements cannot call impure procedures).
    integer :: concurrent_depth = 0
    !> Compiling the specification part of a module.
    logical :: in_module = .false.
    !> The entity being declared has static storage: in a module or the main
    !> program, or a SAVE local of a procedure (kept from call to call).
    logical :: static_decl = .false.
    type(dtype_t), allocatable :: dtypes(:)
    integer :: ndtypes = 0
    !> Coshapes of coarrays declared but whose symbols are not made yet
    !> (scope, name, coshape node), taken by add_symbol.
    integer, allocatable :: pend_co_scope(:), pend_co_shape(:)
    type(name_t), allocatable :: pend_co_name(:)
    integer :: npend_co = 0

    !> Enumeration types: name and number of enumerators.
    type :: enum_t
        character(:), allocatable :: name
        integer :: n = 0
        !> IEEE_CLASS_TYPE and IEEE_ROUND_TYPE: values that can only be
        !> assigned and compared with == and /=.
        logical :: opaque = .false.
        !> C_PTR and C_FUNPTR: opaque values that cannot be compared either
        !> (C_ASSOCIATED compares them).
        logical :: c_pointer = .false.
    end type enum_t
    type(enum_t), allocatable :: enums(:)
    integer :: nenums = 0
    !> Hidden variables (structure temporaries, constants) and the last
    !> structure function result fetched.
    integer :: nhidden = 0
    character(:), allocatable :: last_hidden
    !> Length of the CHARACTER entities of the declaration being processed:
    !> a constant (>= 0), or -1 (deferred, assumed or computed on entry).
    integer :: decl_clen = 1
    integer :: decl_len_node = 0
    logical :: len_is_star = .false., len_is_colon = .false.
    !> Whether the components being added are PRIVATE.
    logical :: comp_private = .false.

    !> The standard's intrinsic subroutines (the functions: STANDARD_FUNCTIONS,
    !> in sf_std).
    character(*), parameter :: STANDARD_SUBROUTINES = ' cpu_time date_and_time execute_command_line split tokenize' // &
        ' get_command get_command_argument get_environment_variable move_alloc mvbits random_init' // &
        ' random_number random_seed system_clock co_broadcast co_max co_min co_reduce co_sum event_query '


    !> The procedures, defined in the submodules sf_compiler_*.
    interface
        module subroutine compile_program(root)
            integer, value :: root
        end subroutine compile_program

        module subroutine declare_ptr_struct_array(e, name, dt, shape)
            integer, value :: e, dt, shape
            character(*), intent(in) :: name
        end subroutine declare_ptr_struct_array

        module recursive logical function ptr_struct_op(t, v, what) result(done)
            integer, value :: t, v, what
        end function ptr_struct_op

        module subroutine mark_recursive_cycles(root)
            integer, value :: root
        end subroutine mark_recursive_cycles

        module logical function is_value_dummy(pid, name) result(yes)
            integer, value :: pid
            character(*), intent(in) :: name
        end function is_value_dummy

        module subroutine implicit_none_stmt(s, sc)
            integer, value :: s, sc
        end subroutine implicit_none_stmt

        module subroutine repl_storage(names, isarr, banks, ids, kinds)
            type(string_t), allocatable, intent(out) :: names(:)
            logical, allocatable, intent(out) :: isarr(:)
            integer, allocatable, intent(out) :: banks(:), ids(:), kinds(:)
        end subroutine repl_storage

        module subroutine repl_module_listing(mname, found, lines, isarr, banks, ids, kinds)
            character(*), intent(in) :: mname
            logical, intent(out) :: found
            type(string_t), allocatable, intent(out) :: lines(:)
            logical, allocatable, intent(out) :: isarr(:)
            integer, allocatable, intent(out) :: banks(:), ids(:), kinds(:)
        end subroutine repl_module_listing

        module integer function push_scope(parent) result(sc)
            integer, value :: parent
        end function push_scope

        module subroutine compile_main(root)
            integer, value :: root
        end subroutine compile_main

        module subroutine declare_internals(host, sc)
            integer, value :: host, sc
        end subroutine declare_internals

        module recursive subroutine compile_internals(host)
            integer, value :: host
        end subroutine compile_internals

        module integer function internal_part(host) result(c)
            integer, value :: host
        end function internal_part

        module subroutine compile_module(m, bodies)
            integer, value :: m
            logical, intent(in) :: bodies
        end subroutine compile_module

        module subroutine add_native_module(name, head, tail)
            character(*), intent(in) :: name, head, tail
        end subroutine add_native_module

        module subroutine native_external(name, flags, specs, calls)
            character(*), intent(in) :: name, flags
            type(name_t), intent(in) :: specs(:), calls(:)
        end subroutine native_external

        module integer function native_index(name) result(k)
            character(*), intent(in) :: name
        end function native_index

        module subroutine check_native_module(m, sc)
            integer, value :: m, sc
        end subroutine check_native_module

        module subroutine check_probe_module(m, sc)
            integer, value :: m, sc
        end subroutine check_probe_module

        module subroutine finish_native()
        end subroutine finish_native

        module function native_unsupported(pid) result(why)
            integer, value :: pid
            character(:), allocatable :: why
        end function native_unsupported

        module subroutine gen_native(pid, lib)
            integer, value :: pid, lib
        end subroutine gen_native

        module function native_wrapper(pid) result(w)
            integer, value :: pid
            character(:), allocatable :: w
        end function native_wrapper

        module function storage_type(ty) result(t)
            integer, value :: ty
            character(:), allocatable :: t
        end function storage_type

        module function exact_type(ty) result(t)
            integer, value :: ty
            character(:), allocatable :: t
        end function exact_type

        module function convert_to(ty, x) result(t)
            integer, value :: ty
            character(*), intent(in) :: x
            character(:), allocatable :: t
        end function convert_to

        module subroutine resolve_access(m, sc, nspec, default_private)
            integer, value :: m, sc, nspec
            logical, intent(in) :: default_private
        end subroutine resolve_access

        module logical function in_module_scope(sc)
            integer, value :: sc
        end function in_module_scope

        module integer function find_proc(node) result(pid)
            integer, value :: node
        end function find_proc

        module integer function find_in_scope(sc, name) result(id)
            integer, value :: sc
            character(*), intent(in) :: name
        end function find_in_scope

        module subroutine import_use(u)
            integer, value :: u
        end subroutine import_use

        module recursive subroutine import_symbol(id, local)
            integer, value :: id
            character(*), intent(in) :: local
        end subroutine import_symbol

        module integer function intrinsic_env() result(sc)
        end function intrinsic_env

        module integer function intrinsic_cbind() result(sc)
        end function intrinsic_cbind

        module logical function stmt_function_def(s) result(yes)
            integer, value :: s
        end function stmt_function_def

        module recursive subroutine stmt_function_expand(n)
            integer, value :: n
        end subroutine stmt_function_expand

        module logical function is_dummy_or_result(name)
            character(*), intent(in) :: name
        end function is_dummy_or_result

        module subroutine declare_function(f, msc)
            integer, value :: f, msc
        end subroutine declare_function

        module integer function interface_proc(name) result(ipid)
            character(*), intent(in) :: name
        end function interface_proc

        module recursive integer function made_proc(name, is_sub, ty, dt, r, rty) result(pid)
            character(*), intent(in) :: name
            logical, intent(in) :: is_sub
            integer, intent(in) :: ty(:), dt(:), r(:), rty
        end function made_proc

        module recursive integer function implicit_proc() result(pid)
        end function implicit_proc

        module recursive logical function called_in(f, name, calls, no_args) result(yes)
            integer, value :: f
            character(*), intent(in) :: name
            logical, intent(in) :: calls
            logical, intent(in), optional :: no_args
        end function called_in

        module recursive subroutine implicit_call(n, id)
            integer, value :: n, id
        end subroutine implicit_call

        module recursive subroutine declare_dummy_interfaces(f, msc)
            integer, value :: f, msc
        end subroutine declare_dummy_interfaces

        module logical function seq_dummy(pid, i) result(yes)
            integer, value :: pid, i
        end function seq_dummy
        module logical function same_interface(a, b) result(yes)
            integer, value :: a, b
        end function same_interface

        module integer function ptab_of(pid) result(t)
            integer, value :: pid
        end function ptab_of

        module subroutine add_ptarget(pid)
            integer, value :: pid
        end subroutine add_ptarget

        module recursive integer function proc_value(k, ipid, what) result(v)
            integer, value :: k, ipid
            character(*), intent(in) :: what
        end function proc_value

        module recursive subroutine declare_procvar(s)
            integer, value :: s
        end subroutine declare_procvar

        module logical function is_assumed_shape(shape) result(yes)
            integer, value :: shape
        end function is_assumed_shape

        module subroutine expand_dummies(pid, ddt, dlo)
            integer, value :: pid
            integer, intent(in) :: ddt(:)
            integer(i8), intent(inout), allocatable :: dlo(:, :)
        end subroutine expand_dummies

        module integer function leaf_storage(full, lf, extra) result(st)
            character(*), intent(in) :: full
            type(leaf_t), intent(in) :: lf
            integer, intent(in), optional :: extra
        end function leaf_storage

        module recursive integer function heap_copy(k, dt, back) result(h)
            integer, value :: k, dt
            logical, intent(in) :: back
        end function heap_copy

        module recursive integer function any_copy(k, back, out) result(h)
            integer, value :: k
            logical, intent(in) :: back
            logical, intent(in), optional :: out
        end function any_copy

        module logical function any_view_ok(k) result(ok)
            integer, value :: k
        end function any_view_ok

        module integer function any_view(k) result(h)
            integer, value :: k
        end function any_view

        module subroutine emit_view(vdt, tgt, hsym)
            integer, value :: vdt, hsym
            integer, intent(in) :: tgt(:)
        end subroutine emit_view

        module recursive subroutine finish_copies(mark)
            integer, value :: mark
        end subroutine finish_copies

        module logical function struct_variable(k) result(yes)
            integer, value :: k
        end function struct_variable

        module recursive subroutine expand_actuals(n, pid, actual)
            integer, value :: n, pid
            integer, intent(out) :: actual(:)
        end subroutine expand_actuals

        module recursive subroutine compile_function(pid)
            integer, value :: pid
        end subroutine compile_function

        module recursive subroutine emit_rebound(arr, shape, assumed)
            integer, value :: arr, shape
            logical, intent(in), optional :: assumed
        end subroutine emit_rebound

        module subroutine declare_result_leaves(pid)
            integer, value :: pid
        end subroutine declare_result_leaves

        module subroutine allocate_result(pid)
            integer, value :: pid
        end subroutine allocate_result

        module subroutine allocate_automatic(arr, shape, name)
            integer, value :: arr, shape
            character(*), intent(in) :: name
        end subroutine allocate_automatic

        module recursive subroutine emit_return()
        end subroutine emit_return

        module subroutine open_frame(pid)
            integer, value :: pid
        end subroutine open_frame

        module subroutine frame_epilogue(pid)
            integer, value :: pid
        end subroutine frame_epilogue

        module subroutine close_frame(pid)
            integer, value :: pid
        end subroutine close_frame

        module recursive integer function user_call_rank(n, pid) result(r)
            integer, value :: n, pid
        end function user_call_rank

        module recursive function gen_user_call(n, pid) result(v)
            integer, value :: n, pid
            type(val_t) :: v
        end function gen_user_call

        module recursive subroutine gnu_parts(arr, count, ty)
            integer, value :: arr, count, ty
        end subroutine gnu_parts

        module recursive integer function pointer_result_target(n) result(ref)
            integer, value :: n
        end function pointer_result_target

        module logical function scalar_pointer_call(n)
            integer, value :: n
        end function scalar_pointer_call

        module recursive integer function element_start(k, idx) result(arr)
            integer, value :: k
            integer, intent(out) :: idx
        end function element_start

        module logical function definable_actual(k) result(yes)
            integer, value :: k
        end function definable_actual

        module integer function alloc_handle_of(k) result(id)
            integer, value :: k
        end function alloc_handle_of

        module recursive logical function alloc_dt_actual(k, poly) result(yes)
            integer, value :: k
            logical, intent(out) :: poly
        end function alloc_dt_actual

        module integer function alloc_actual(k, pid, i, what) result(arr)
            integer, value :: k, pid, i
            character(*), intent(in) :: what
        end function alloc_actual

        module recursive subroutine emit_call(n, pid, actual)
            integer, value :: n, pid
            integer, intent(in) :: actual(:)
        end subroutine emit_call

        module subroutine build_dispatch()
        end subroutine build_dispatch

        module subroutine build_ptabs()
        end subroutine build_ptabs

        module integer function stub(base, pid) result(entry)
            integer, value :: base, pid
        end function stub

        module subroutine pass_absent(pid, i)
            integer, value :: pid, i
        end subroutine pass_absent

        module subroutine pass_present(pid, i)
            integer, value :: pid, i
        end subroutine pass_present

        module logical function passes_optional(k, pid, i) result(yes)
            integer, value :: k, pid, i
        end function passes_optional

        module recursive integer function present_actual(k, pid, i) result(c)
            integer, value :: k, pid, i
        end function present_actual

        module logical function deferred_element(k, pid, i, id) result(yes)
            integer, value :: k, pid, i
            integer, intent(out) :: id
        end function deferred_element

        module logical function passes_optional_back(k, pid, i) result(yes)
            integer, value :: k, pid, i
        end function passes_optional_back

        module integer function passed_store(k) result(st)
            integer, value :: k
        end function passed_store

        module subroutine pass_optional(pid, i, k)
            integer, value :: pid, i, k
        end subroutine pass_optional

        module subroutine grow_pending(pid)
            integer, value :: pid
        end subroutine grow_pending

        module subroutine add_edge(from, to)
            integer, value :: from, to
        end subroutine add_edge

        module subroutine truncate_code(saved)
            integer, value :: saved
        end subroutine truncate_code

        module subroutine check_recursion()
        end subroutine check_recursion

        module function kind_word(pid) result(w)
            integer, value :: pid
            character(:), allocatable :: w
        end function kind_word

        module recursive logical function reaches(from, target, seen) result(r)
            integer, value :: from, target
            logical, intent(inout) :: seen(:)
        end function reaches

        module subroutine locate(n)
            integer, value :: n
        end subroutine locate

        module subroutine error(msg)
            character(*), intent(in) :: msg
        end subroutine error

        module subroutine error_at(n, msg)
            integer, value :: n
            character(*), intent(in) :: msg
        end subroutine error_at

        module function type_name(ty) result(s)
            integer, value :: ty
            character(:), allocatable :: s
        end function type_name

        module function upper(s) result(r)
            character(*), intent(in) :: s
            character(len(s)) :: r
        end function upper

        module logical function is_int(ty)
            integer, value :: ty
        end function is_int

        module logical function is_logical(ty)
            integer, value :: ty
        end function is_logical

        module integer function logical_type(k)
            integer, value :: k
        end function logical_type

        module logical function is_real(ty)
            integer, value :: ty
        end function is_real

        module logical function is_complex(ty)
            integer, value :: ty
        end function is_complex

        module logical function is_numeric(ty)
            integer, value :: ty
        end function is_numeric

        module integer function complex_type(k)
            integer, value :: k
        end function complex_type

        module integer function kind_of(ty)
            integer, value :: ty
        end function kind_of

        module integer function bank_of(ty)
            integer, value :: ty
        end function bank_of

        module integer function int_type(k)
            integer, value :: k
        end function int_type

        module integer function real_type(k)
            integer, value :: k
        end function real_type

        module integer function common_type(t1, t2)
            integer, value :: t1, t2
        end function common_type

        module function temp(ty) result(v)
            integer, value :: ty
            type(val_t) :: v
        end function temp

        module recursive function convert(v, ty) result(r)
            type(val_t), intent(in) :: v
            integer, value :: ty
            type(val_t) :: r
        end function convert

        module integer function find_symbol(sc, name, first) result(id)
            integer, value :: sc
            character(*), intent(in) :: name
            logical, intent(in) :: first
        end function find_symbol

        module subroutine index_symbol(id)
            integer, value :: id
        end subroutine index_symbol

        module integer function lookup(name) result(id)
            character(*), intent(in) :: name
        end function lookup

        module integer function add_symbol(name, ty, slot, is_param) result(id)
            character(*), intent(in) :: name
            integer, value :: ty, slot
            logical, intent(in) :: is_param
        end function add_symbol

        module subroutine implicit_finit(id)
            integer, value :: id
        end subroutine implicit_finit

        module function implicit_hint() result(s)
            character(:), allocatable :: s
        end function implicit_hint

        module integer function variable(name) result(id)
            character(*), intent(in) :: name
        end function variable

        module function private_hint(name) result(s)
            character(*), intent(in) :: name
            character(:), allocatable :: s
        end function private_hint

        module integer function implicit_type(name, scope) result(ty)
            character(*), intent(in) :: name
            integer, intent(in), optional :: scope
        end function implicit_type

        module subroutine declare_interface(s)
            integer, value :: s
        end subroutine declare_interface

        module integer function merged_generic(g1, g2, name) result(gid)
            integer, value :: g1, g2
            character(*), intent(in) :: name
        end function merged_generic

        module subroutine resolve_generic(gid)
            integer, value :: gid
        end subroutine resolve_generic

        module recursive integer function choose_specific(gid, args) result(pid)
            integer, value :: gid
            integer, intent(in) :: args(:)
        end function choose_specific

        module recursive logical function specific_matches(pid, args) result(ok)
            integer, value :: pid
            integer, intent(in) :: args(:)
        end function specific_matches

        module function proc_alias(pid) result(alias)
            integer, value :: pid
            character(:), allocatable :: alias
        end function proc_alias

        module recursive subroutine resolve_generic_use(n)
            integer, value :: n
        end subroutine resolve_generic_use

        module recursive logical function type_bound_use(n, gname, args) result(done)
            integer, value :: n
            character(*), intent(in) :: gname
            integer, intent(in) :: args(:)
        end function type_bound_use

        module function op_symbol_of(op, unary) result(t)
            integer, value :: op
            logical, intent(in) :: unary
            character(:), allocatable :: t
        end function op_symbol_of

        module subroutine check_interface(s)
            integer, value :: s
        end subroutine check_interface

        module subroutine gen_data(s)
            integer, value :: s
        end subroutine gen_data

        module subroutine intrinsic_stmt(s)
            integer, value :: s
        end subroutine intrinsic_stmt

        module subroutine intrinsic_references(u)
            integer, value :: u
        end subroutine intrinsic_references

        module logical function intrinsic_type_decl(s, e) result(yes)
            integer, value :: s, e
        end function intrinsic_type_decl

        module logical function external_type_decl(s, e, ty) result(yes)
            integer, value :: s, e, ty
        end function external_type_decl

        module subroutine declare_external_here(id, iface)
            integer, value :: id
            logical, intent(in) :: iface
        end subroutine declare_external_here

        module subroutine check_external_interface(n, pid)
            integer, value :: n, pid
        end subroutine check_external_interface

        module subroutine check_external_type(n, pid)
            integer, value :: n, pid
        end subroutine check_external_type

        module subroutine implicit_decl(s, base, k)
            integer, value :: s
            integer, intent(out) :: base, k
        end subroutine implicit_decl

        module recursive subroutine declare(s)
            integer, value :: s
        end subroutine declare

        module subroutine char_length(s, is_param, is_alloc)
            integer, value :: s
            logical, intent(in) :: is_param, is_alloc
        end subroutine char_length

        module subroutine init_length(slot, len_node)
            integer, value :: slot, len_node
        end subroutine init_length

        module function kind_message(what, k) result(msg)
            character(*), intent(in) :: what
            integer, value :: k
            character(:), allocatable :: msg
        end function kind_message

        module function fit_text(s, n) result(r)
            character(*), intent(in) :: s
            integer, value :: n
            character(:), allocatable :: r
        end function fit_text

        module subroutine set_protected(name, attrs)
            character(*), intent(in) :: name
            integer, value :: attrs
        end subroutine set_protected

        module subroutine set_access(name, attrs)
            character(*), intent(in) :: name
            integer, value :: attrs
        end subroutine set_access

        module subroutine declare_array(e, name, ty, shape, is_param, is_alloc)
            integer, value :: e, ty, shape
            character(*), intent(in) :: name
            logical, intent(in) :: is_param, is_alloc
        end subroutine declare_array

        module subroutine emit_afree(arr)
            integer, value :: arr
        end subroutine emit_afree

        module subroutine init_array(arr, ty, r, rhs, name, implied)
            integer, value :: arr, ty, r, rhs
            character(*), intent(in) :: name
            logical, intent(in) :: implied
        end subroutine init_array

        module recursive integer function const_value(n, ty, name) result(slot)
            integer, value :: n, ty
            character(*), intent(in) :: name
        end function const_value

        module recursive integer(i8) function const_int(n) result(value)
            integer, value :: n
        end function const_int

        module function constant_int(value, ty) result(v)
            integer(i8), intent(in) :: value
            integer, value :: ty
            type(val_t) :: v
        end function constant_int

        module function constant_quad(value) result(v)
            real(qp), intent(in) :: value
            type(val_t) :: v
        end function constant_quad

        module function constant_real(value, ty) result(v)
            real(dp), intent(in) :: value
            integer, value :: ty
            type(val_t) :: v
        end function constant_real

        module recursive function gen_is_contiguous(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_is_contiguous

        module integer(i8) function boz_int(n, k) result(value)
            integer, value :: n, k
        end function boz_int

        module real(dp) function boz_real(n, k) result(value)
            integer, value :: n, k
        end function boz_real

        module integer function boz_compare(a, b) result(c)
            integer, value :: a, b
        end function boz_compare

        module recursive subroutine gen_stmt(s)
            integer, value :: s
        end subroutine gen_stmt

        module recursive subroutine gen_stmt1(s)
            integer, value :: s
        end subroutine gen_stmt1

        module recursive subroutine gen_block(parent)
            integer, value :: parent
        end subroutine gen_block

        module recursive subroutine gen_select_type(s)
            integer, value :: s
        end subroutine gen_select_type

        module subroutine declare_pointer(e, name, ty, shape, clen, attrs)
            integer, value :: e, ty, shape, clen, attrs
            character(*), intent(in) :: name
        end subroutine declare_pointer

        module subroutine check_pure_pointer(t)
            integer, value :: t
        end subroutine check_pure_pointer

        module recursive subroutine gen_ptr_assign(t, v)
            integer, value :: t, v
        end subroutine gen_ptr_assign

        module logical function is_dummy_symbol(id)
            integer, value :: id
        end function is_dummy_symbol

        module recursive subroutine gen_nullify(s)
            integer, value :: s
        end subroutine gen_nullify

        module recursive function gen_associated(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_associated

        module recursive subroutine gen_block_construct(s)
            integer, value :: s
        end subroutine gen_block_construct

        module subroutine enter_block()
        end subroutine enter_block

        module recursive subroutine gen_associate(s)
            integer, value :: s
        end subroutine gen_associate

        module subroutine alias_symbol(an, id)
            character(*), intent(in) :: an
            integer, value :: id
        end subroutine alias_symbol

        module subroutine alias_section(an, sel, base)
            character(*), intent(in) :: an
            integer, value :: sel, base
        end subroutine alias_section

        module recursive integer function designator_base(n) result(id)
            integer, value :: n
        end function designator_base

        module recursive subroutine freeze_subscripts(n)
            integer, value :: n
        end subroutine freeze_subscripts

        module recursive integer function frozen(e) result(h)
            integer, value :: e
        end function frozen

        module recursive subroutine copy_into(an, sel, readonly)
            character(*), intent(in) :: an
            integer, value :: sel
            logical, intent(in) :: readonly
        end subroutine copy_into

        module subroutine begin_labels()
        end subroutine begin_labels

        module subroutine define_label(s)
            integer, value :: s
        end subroutine define_label

        module function here(num, pc, n) result(l)
            integer, value :: num, pc, n
            type(label_t) :: l
        end function here

        module subroutine branch_to(num, pc, n)
            integer, value :: num, pc, n
        end subroutine branch_to

        module subroutine resolve_labels()
        end subroutine resolve_labels

        module recursive subroutine gen_goto(s)
            integer, value :: s
        end subroutine gen_goto

        module subroutine gen_io_branches(s, ios, user, reading)
            integer, value :: s, ios
            logical, intent(in) :: user, reading
        end subroutine gen_io_branches

        module logical function retarget(pc0, t, dest, bank) result(ok)
            integer, value :: pc0, t, dest, bank
        end function retarget

        module recursive subroutine gen_assign(s)
            integer, value :: s
        end subroutine gen_assign

        module subroutine allocate_scalar_if_needed(id)
            integer, value :: id
        end subroutine allocate_scalar_if_needed

        module integer function find_type(name) result(dt)
            character(*), intent(in) :: name
        end function find_type

        module function dt_name(dt) result(s)
            integer, value :: dt
            character(:), allocatable :: s
        end function dt_name

        module subroutine constant_shape(shape, name, lo, ext, ndef)
            integer, value :: shape
            character(*), intent(in) :: name
            integer(i8), intent(out) :: lo(MAX_RANK), ext(MAX_RANK)
            integer, intent(out) :: ndef
        end subroutine constant_shape

        module recursive subroutine compile_typedef(n)
            integer, value :: n
        end subroutine compile_typedef

        module recursive subroutine resolve_pdt_decl(s)
            integer, value :: s
        end subroutine resolve_pdt_decl

        module integer function tparam_inquiry(n) result(r)
            integer, value :: n
        end function tparam_inquiry

        module logical function pdt_compatible(ddt, adt) result(yes)
            integer, value :: ddt, adt
        end function pdt_compatible

        module integer function pdt_runtime_list(s) result(list)
            integer, value :: s
        end function pdt_runtime_list

        module recursive subroutine pdt_runtime_init(name, dt, list, ashape)
            character(*), intent(in) :: name
            integer, value :: dt, list, ashape
        end subroutine pdt_runtime_init

        module subroutine compile_enum_type(n)
            integer, value :: n
        end subroutine compile_enum_type

        module logical function is_enum(ty)
            integer, value :: ty
        end function is_enum

        module integer function enum_decl_type(name) result(ty)
            character(*), intent(in) :: name
        end function enum_decl_type

        module recursive function gen_enum_ctor(n, eid) result(v)
            integer, value :: n, eid
            type(val_t) :: v
        end function gen_enum_ctor

        module recursive function gen_enum_step(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_enum_step

        module integer function concurrent_index_type(h, sp, what) result(ty)
            integer, value :: h, sp
            character(*), intent(in) :: what
        end function concurrent_index_type

        module recursive subroutine gen_do_concurrent(s)
            integer, value :: s
        end subroutine gen_do_concurrent

        module integer function intrinsic_ieee() result(sc)
        end function intrinsic_ieee

        module subroutine ieee_resolve(n)
            integer, value :: n
        end subroutine ieee_resolve

        module recursive function gen_c_pointer_fn(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_c_pointer_fn

        module recursive subroutine gen_c_pointer_sub(s)
            integer, value :: s
        end subroutine gen_c_pointer_sub

        module integer function add_opaque_type(name) result(eid)
            character(*), intent(in) :: name
        end function add_opaque_type

        module function c_pointer_message(k) result(msg)
            integer, value :: k
            character(:), allocatable :: msg
        end function c_pointer_message

        module logical function is_ieee_call(name)
            character(*), intent(in) :: name
        end function is_ieee_call

        module recursive function gen_ieee(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_ieee

        module subroutine check_opaque(ty, what)
            integer, value :: ty
            character(*), intent(in) :: what
        end subroutine check_opaque

        module subroutine target_actual(k, pid, i, what, kind, tgt, tidx)
            integer, value :: k, pid, i
            character(*), intent(in) :: what
            integer, intent(out) :: kind, tgt, tidx
        end subroutine target_actual

        module subroutine pass_target(pid, i, kind, tgt, tidx)
            integer, value :: pid, i, kind, tgt, tidx
        end subroutine pass_target

        module integer function any_attr(n) result(attr)
            integer, value :: n
        end function any_attr

        module logical function aliasable(dt) result(yes)
            integer, value :: dt
        end function aliasable

        module subroutine make_heap(dt)
            integer, value :: dt
        end subroutine make_heap

        module subroutine make_wrappers()
        end subroutine make_wrappers

        module logical function is_any_node(n) result(yes)
            integer, value :: n
        end function is_any_node

        module integer function any_array_sym(n) result(id)
            integer, value :: n
        end function any_array_sym

        module logical function any_array_dummy(pid, i)
            integer, value :: pid, i
        end function any_array_dummy

        module subroutine check_any_array_actual(k, pid, i)
            integer, value :: k, pid, i
        end subroutine check_any_array_actual

        module integer function any_type_code(ty)
            integer, value :: ty
        end function any_type_code

        module function any_array_type(id) result(code)
            integer, value :: id
            type(val_t) :: code
        end function any_array_type

        module recursive subroutine any_element(e, id, hid, row, back, out)
            integer, value :: e, id, hid, row
            logical, intent(in) :: back
            logical, intent(in), optional :: out
        end subroutine any_element

        module subroutine wrapper_store_defined(w, row, e)
            integer, value :: w, row, e
        end subroutine wrapper_store_defined

        module function wrapper_value(w, h) result(e)
            integer, value :: w, h
            integer :: e
        end function wrapper_value

        module subroutine any_combine(hsym, t, row)
            integer, value :: hsym, row
            type(val_t), intent(in) :: t
        end subroutine any_combine

        module recursive integer function any_value(e, row, w, out) result(hid)
            integer, value :: e
            integer, intent(out) :: row, w
            logical, intent(in), optional :: out
        end function any_value

        module recursive subroutine any_store(t, e, keep_old)
            integer, value :: t, e
            logical, intent(in), optional :: keep_old
        end subroutine any_store

        module logical function any_pointer(t)
            integer, value :: t
        end function any_pointer

        module subroutine finalize_any(slot)
            integer, value :: slot
        end subroutine finalize_any

        module subroutine check_tree_whole(n)
            integer, value :: n
        end subroutine check_tree_whole

        module subroutine tree_final_check(dt)
            integer, value :: dt
        end subroutine tree_final_check

        module subroutine gen_any_finalizer()
        end subroutine gen_any_finalizer

        module recursive subroutine any_array_assign(t, v)
            integer, value :: t, v
        end subroutine any_array_assign

        module recursive subroutine raw_store(t, v)
            integer, value :: t, v
        end subroutine raw_store

        module function tid_name(dt) result(nm)
            integer, value :: dt
            character(:), allocatable :: nm
        end function tid_name

        module logical function extends_type(t, base) result(yes)
            integer, value :: t, base
        end function extends_type

        module recursive subroutine new_object(hsym, dt)
            integer, value :: hsym, dt
        end subroutine new_object

        module recursive subroutine clone_object(hsym, src, dt)
            integer, value :: hsym, src, dt
        end subroutine clone_object

        module recursive subroutine copy_owned(t, v, dt, unset)
            integer, value :: t, v, dt
            character(*), intent(in), optional :: unset
        end subroutine copy_owned

        module integer function hidden_handle() result(hid)
        end function hidden_handle

        module function name_node_of(hid) result(e)
            integer, value :: hid
            integer :: e
        end function name_node_of

        module function heap_name(dt) result(nm)
            integer, value :: dt
            character(:), allocatable :: nm
        end function heap_name

        module subroutine alias_heap(dt)
            integer, value :: dt
        end subroutine alias_heap

        module integer function heap_element(dt, h, poly) result(e)
            integer, value :: dt, h
            logical, intent(in), optional :: poly
        end function heap_element

        module recursive integer function dt_handle(n, dt, poly) result(h)
            integer, value :: n
            integer, intent(out) :: dt
            logical, intent(out), optional :: poly
        end function dt_handle

        module recursive integer function dt_deref(n) result(r)
            integer, value :: n
        end function dt_deref

        module recursive logical function fin_static(dt) result(yes)
            integer, value :: dt
        end function fin_static

        module recursive logical function needs_final(dt, poly) result(yes)
            integer, value :: dt
            logical, intent(in) :: poly
        end function needs_final

        module integer function final_proc(dt, r, elem) result(pid)
            integer, value :: dt, r
            logical, intent(in) :: elem
        end function final_proc

        module integer function checked_final(dt, k) result(pid)
            integer, value :: dt, k
        end function checked_final

        module subroutine check_finals()
        end subroutine check_finals

        module recursive subroutine call_final(pid, n)
            integer, value :: pid, n
        end subroutine call_final

        module function comp_node(n, name) result(c)
            integer, value :: n
            character(*), intent(in) :: name
            integer :: c
        end function comp_node

        module recursive subroutine finalize_obj(n, dt, mode)
            integer, value :: n, dt, mode
        end subroutine finalize_obj

        module recursive subroutine finalize_row(h, t)
            integer, value :: h, t
        end subroutine finalize_row

        module recursive subroutine make_finalizer(t)
            integer, value :: t
        end subroutine make_finalizer

        module recursive subroutine finalize_arr(n, dt)
            integer, value :: n, dt
        end subroutine finalize_arr

        module recursive subroutine finalize_handle(h, dt, poly, mode)
            integer, value :: h, dt
            logical, intent(in) :: poly
            integer, intent(in), optional :: mode
        end subroutine finalize_handle

        module recursive subroutine finalize_entity(name)
            character(*), intent(in) :: name
        end subroutine finalize_entity

        module function alloc_call(name) result(c)
            character(*), intent(in) :: name
            integer :: c
        end function alloc_call

        module recursive subroutine finalize_target(t, dt)
            integer, value :: t, dt
        end subroutine finalize_target

        module subroutine register_local(name, dt, poly, attrs)
            character(*), intent(in) :: name
            integer, value :: dt, attrs
            logical, intent(in) :: poly
        end subroutine register_local

        module recursive subroutine finalize_locals(mark)
            integer, value :: mark
        end subroutine finalize_locals

        module subroutine pend_result(name, dt)
            character(*), intent(in) :: name
            integer, value :: dt
        end subroutine pend_result

        module recursive subroutine flush_results(mark)
            integer, value :: mark
        end subroutine flush_results

        module logical function final_out(pid, i) result(yes)
            integer, value :: pid, i
        end function final_out

        module logical function box_dummy(pid, i) result(yes)
            integer, value :: pid, i
        end function box_dummy

        module logical function has_array_arg(s) result(yes)
            integer, value :: s
        end function has_array_arg

        module recursive subroutine gen_elemental_call(s)
            integer, value :: s
        end subroutine gen_elemental_call

        module recursive function array_temp(k) result(tname)
            integer, value :: k
            character(:), allocatable :: tname
        end function array_temp

        module logical function alloc_scalars(s) result(yes)
            integer, value :: s
        end function alloc_scalars

        module integer function class_array_dt(n) result(dt)
            integer, value :: n
        end function class_array_dt

        module logical function is_class_array(id) result(yes)
            integer, value :: id
        end function is_class_array

        module subroutine declare_class_array(e, s, dt, attrs)
            integer, value :: e, s, dt, attrs
        end subroutine declare_class_array

        module integer function bound_call(name, arr) result(c)
            character(*), intent(in) :: name, arr
        end function bound_call

        module integer function element_of(arr, iv) result(c)
            character(*), intent(in) :: arr
            integer, value :: iv
        end function element_of

        module recursive subroutine loop_begin(arr, iv, top, jexit)
            character(*), intent(in) :: arr
            integer, intent(out) :: iv, top, jexit
        end subroutine loop_begin

        module subroutine loop_end(iv, top, jexit)
            integer, value :: iv, top, jexit
        end subroutine loop_end

        module recursive subroutine alloc_handles(kind, hname, item)
            integer, value :: kind, item
            character(*), intent(in) :: hname
        end subroutine alloc_handles

        module recursive integer function array_heap_copy(k, dt, back) result(h)
            integer, value :: k, dt
            logical, intent(in) :: back
        end function array_heap_copy

        module recursive subroutine finish_array_copy(cb)
            type(copyback_t), intent(in) :: cb
        end subroutine finish_array_copy

        module subroutine declare_any(s)
            integer, value :: s
        end subroutine declare_any

        module subroutine declare_dtptr(e, name, dt)
            integer, value :: e, dt
            character(*), intent(in) :: name
        end subroutine declare_dtptr

        module recursive subroutine gen_dt_ptr_assign(h, dt, v)
            integer, value :: h, dt, v
        end subroutine gen_dt_ptr_assign

        module recursive subroutine heap_new(h, dt)
            integer, value :: h, dt
        end subroutine heap_new

        module subroutine add_binding(dt, d)
            integer, value :: dt, d
        end subroutine add_binding

        module subroutine set_binding(dt, k, d)
            integer, value :: dt, k, d
        end subroutine set_binding

        module recursive integer function component_path_len(dt, name) result(n)
            integer, value :: dt
            character(*), intent(in) :: name
        end function component_path_len

        module integer function find_tgen(dt, name) result(k)
            integer, value :: dt
            character(*), intent(in) :: name
        end function find_tgen

        module integer function binding_proc(dt, b) result(pid)
            integer, value :: dt, b
        end function binding_proc

        module recursive function choose_tbinding(dt, g, obj, args) result(bname)
            integer, value :: dt, g, obj
            integer, intent(in) :: args(:)
            character(:), allocatable :: bname
        end function choose_tbinding

        module integer function find_binding(dt, name) result(k)
            integer, value :: dt
            character(*), intent(in) :: name
        end function find_binding

        module recursive subroutine rewrite_binding_call(n, comp, stmt)
            integer, value :: n, comp
            logical, intent(in) :: stmt
        end subroutine rewrite_binding_call

        module subroutine new_dispatch(n, dt, binding, base, pass)
            integer, value :: n, dt, base, pass
            character(*), intent(in) :: binding
        end subroutine new_dispatch

        module integer function new_ppc(name) result(k)
            character(*), intent(in) :: name
        end function new_ppc

        module integer(i8) function ppc_default(e, k) result(v)
            integer, value :: e, k
        end function ppc_default
        module subroutine resolve_ppc_defaults()
        end subroutine resolve_ppc_defaults
        module integer function ppc_proc(k) result(pid)
            integer, value :: k
        end function ppc_proc

        module recursive integer function ppc_leaf(n, dt) result(m)
            integer, value :: n
            integer, intent(out) :: dt
        end function ppc_leaf

        module recursive logical function ppc_call(n, comp) result(yes)
            integer, value :: n, comp
        end function ppc_call

        module recursive logical function is_binding_ref(n) result(yes)
            integer, value :: n
        end function is_binding_ref

        module subroutine add_component(dt, cname, ty, cdt, crank, lo, ext, clen, init_slot, alloc, deferred, pointer, ptr_scalar)
            integer, value :: dt, ty, cdt, crank, clen, init_slot
            logical, intent(in) :: alloc, deferred, pointer, ptr_scalar
            character(*), intent(in) :: cname
            integer(i8), intent(in) :: lo(MAX_RANK), ext(MAX_RANK)
        end subroutine add_component

        module subroutine push_leaf_def(dt, lf)
            integer, value :: dt
            type(leaf_t), intent(in) :: lf
        end subroutine push_leaf_def

        module recursive subroutine declare_dt(s)
            integer, value :: s
        end subroutine declare_dt

        module recursive subroutine declare_dt_var(name, dt, shape, is_alloc)
            character(*), intent(in) :: name
            integer, value :: dt, shape
            logical, intent(in) :: is_alloc
        end subroutine declare_dt_var

        module subroutine make_leaf(full, lf, r, olo, oext, is_alloc)
            character(*), intent(in) :: full
            type(leaf_t), intent(in) :: lf
            integer, value :: r
            integer(i8), intent(in) :: olo(MAX_RANK), oext(MAX_RANK)
            logical, intent(in) :: is_alloc
        end subroutine make_leaf

        module subroutine copy_initial(slot, from, ty)
            integer, value :: slot, from, ty
        end subroutine copy_initial

        module subroutine allocate_constant(arr, lo, ext, r)
            integer, value :: arr, r
            integer(i8), intent(in) :: lo(MAX_RANK), ext(MAX_RANK)
        end subroutine allocate_constant

        module recursive subroutine resolve(n, sr, found)
            integer, value :: n
            type(sref_t), intent(out) :: sr
            logical, intent(out) :: found
        end subroutine resolve

        module function leaf_node(sr, m) result(e)
            type(sref_t), intent(in) :: sr
            integer, value :: m
            integer :: e
        end function leaf_node

        module integer function struct_rank(sr) result(r)
            type(sref_t), intent(in) :: sr
        end function struct_rank

        module recursive subroutine canon_tree(n)
            integer, value :: n
        end subroutine canon_tree

        module recursive subroutine canon_fields(n)
            integer, value :: n
        end subroutine canon_fields

        module recursive integer function canon_leaf(n) result(r)
            integer, value :: n
        end function canon_leaf

        module recursive integer function struct_parent(a) result(r)
            integer, value :: a
        end function struct_parent

        module recursive integer function deref(n) result(r)
            integer, value :: n
        end function deref

        module integer function pointer_of(n) result(id)
            integer, value :: n
        end function pointer_of

        module recursive integer function shared_actual(k, pid, i, ss) result(t)
            integer, value :: k, pid, i
            type(subs_t), intent(out) :: ss
        end function shared_actual

        module recursive logical function is_struct(n, dt) result(yes)
            integer, value :: n
            integer, intent(out) :: dt
        end function is_struct

        module recursive subroutine struct_ref(n, sr)
            integer, value :: n
            type(sref_t), intent(out) :: sr
        end subroutine struct_ref

        module function hidden_struct(dt, rank) result(name)
            integer, value :: dt
            integer, intent(in), optional :: rank
            character(:), allocatable :: name
        end function hidden_struct

        module recursive subroutine lower_box_implied_dos(s, mark)
            integer, value :: s
            logical, intent(in) :: mark
        end subroutine lower_box_implied_dos

        module integer function plain_scalar_actual(k, ty) result(id)
            integer, value :: k, ty
        end function plain_scalar_actual

        module subroutine emit_assignment(t, v)
            integer, value :: t, v
        end subroutine emit_assignment

        module recursive logical function assign_polymorphic(t, v) result(done)
            integer, value :: t, v
        end function assign_polymorphic

        module recursive subroutine assign_struct_constructor(t, cons, dt)
            integer, value :: t, cons, dt
        end subroutine assign_struct_constructor

        module recursive subroutine assign_struct(tr, src)
            type(sref_t), intent(in) :: tr
            integer, value :: src
        end subroutine assign_struct

        module recursive subroutine assign_extended_constructor(tr, src, dt)
            type(sref_t), intent(in) :: tr
            integer, value :: src, dt
        end subroutine assign_extended_constructor

        module recursive integer function ragged_ref(e, sid) result(r)
            integer, value :: e, sid
        end function ragged_ref

        module recursive integer function window_object(sr) result(r)
            type(sref_t), intent(in) :: sr
        end function window_object

        module recursive subroutine bind_window(w)
            integer, value :: w
        end subroutine bind_window

        module subroutine unbind_windows(mark)
            integer, value :: mark
        end subroutine unbind_windows

        module recursive subroutine bind_statement_windows(s)
            integer, value :: s
        end subroutine bind_statement_windows

        module recursive logical function own_element_only(st, f) result(yes)
            integer, value :: st, f
        end function own_element_only

        module recursive subroutine struct_section_items(n, reading)
            integer, value :: n
            logical, intent(in) :: reading
        end subroutine struct_section_items

        module recursive logical function struct_merge(n) result(yes)
            integer, value :: n
        end function struct_merge

        module recursive logical function struct_intrinsic(n, fn) result(yes)
            integer, value :: n
            character(*), intent(in) :: fn
        end function struct_intrinsic

        module integer function kid_value(k) result(v)
            integer, value :: k
        end function kid_value

        module subroutine frame_keep(bank, at)
            integer, value :: bank, at
        end subroutine frame_keep

        module recursive function elemental_results(n, pid) result(name)
            integer, value :: n, pid
            character(:), allocatable :: name
        end function elemental_results

        module recursive integer function loop_element(k) result(e)
            integer, value :: k
        end function loop_element

        module recursive subroutine add_subobjects(prefix, dt)
            character(*), intent(in) :: prefix
            integer, value :: dt
        end subroutine add_subobjects

        module logical function hidden_component(dt, c)
            integer, value :: dt, c
        end function hidden_component

        module subroutine check_ctor_access(dt, actual, first, n)
            integer, intent(in) :: dt, actual(:), first, n
        end subroutine check_ctor_access

        module recursive integer function ctor_count(t) result(n)
            integer, value :: t
        end function ctor_count

        module recursive subroutine own_components(tr, own, dt)
            type(sref_t), intent(in) :: tr
            integer, value :: own, dt
        end subroutine own_components

        module recursive subroutine owned_from(t, v, lf)
            integer, value :: t, v
            type(leaf_t), intent(in) :: lf
        end subroutine owned_from

        module recursive subroutine assign_leaf(t, v, lf)
            integer, value :: t, v
            type(leaf_t), intent(in) :: lf
        end subroutine assign_leaf

        module recursive integer function struct_value(n) result(r)
            integer, value :: n
        end function struct_value

        module recursive function loc_along_dim(which, src, dim, mask, value, back) result(av)
            integer, value :: which, src, dim, mask, value, back
            type(val_t) :: av
        end function loc_along_dim

        module subroutine note_coshapes(s)
            integer, value :: s
        end subroutine note_coshapes

        module recursive subroutine caf_rewrite(n)
            integer, value :: n
        end subroutine caf_rewrite

        module recursive integer function copy_tree(n) result(c)
            integer, value :: n
        end function copy_tree

        module recursive subroutine complex_part(n)
            integer, value :: n
        end subroutine complex_part

        module subroutine gen_caf_stmt(s)
            integer, value :: s
        end subroutine gen_caf_stmt

        module subroutine declare_namelist(s)
            integer, value :: s
        end subroutine declare_namelist

        module integer function namelist_of(fn) result(id)
            integer, value :: fn
        end function namelist_of

        module subroutine gen_namelist_items(gid)
            integer, value :: gid
        end subroutine gen_namelist_items

        module subroutine typeof_from_symbol(d)
            integer, value :: d
        end subroutine typeof_from_symbol

        module recursive subroutine expand_bounds(n)
            integer, value :: n
        end subroutine expand_bounds

        module recursive subroutine expand_multi(n)
            integer, value :: n
        end subroutine expand_multi

        module function boz_as(n, ty) result(c)
            integer, value :: n, ty
            integer :: c
        end function boz_as

        module recursive integer function mode_slot(e, code) result(slot)
            integer, value :: e, code
        end function mode_slot

        module recursive subroutine gen_io_modes(s)
            integer, value :: s
        end subroutine gen_io_modes

        module recursive subroutine gen_tokenize(s)
            integer, value :: s
        end subroutine gen_tokenize

        module recursive function gen_conditional(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_conditional

        module recursive function gen_conditional_array(n) result(av)
            integer, value :: n
            type(val_t) :: av
        end function gen_conditional_array

        module recursive logical function lower_conditional_call(s) result(done)
            integer, value :: s
        end function lower_conditional_call

        module recursive function assumed_rank_actual(k, out) result(v)
            integer, value :: k
            logical, intent(in), optional :: out
            type(val_t) :: v
        end function assumed_rank_actual

        module logical function is_assumed_rank_name(k) result(yes)
            integer, value :: k
        end function is_assumed_rank_name

        module subroutine check_assumed_rank_uses(f)
            integer, value :: f
        end subroutine check_assumed_rank_uses

        module recursive subroutine gen_select_rank(s)
            integer, value :: s
        end subroutine gen_select_rank

        module logical function alloc_variable_for(v, lf) result(yes)
            integer, value :: v
            type(leaf_t), intent(in) :: lf
        end function alloc_variable_for

        module subroutine clear_leaf(t, lf)
            integer, value :: t
            type(leaf_t), intent(in) :: lf
        end subroutine clear_leaf

        module logical function has_default(lf)
            type(leaf_t), intent(in) :: lf
        end function has_default

        module subroutine fill_default(arr, lf, static)
            integer, value :: arr
            type(leaf_t), intent(in) :: lf
            logical, intent(in) :: static
        end subroutine fill_default

        module function constant_node(lf) result(e)
            type(leaf_t), intent(in) :: lf
            integer :: e
        end function constant_node

        module integer function proxy_leaf(id) result(lid)
            integer, value :: id
        end function proxy_leaf

        module recursive subroutine struct_array_items(n, reading)
            integer, value :: n
            logical, intent(in) :: reading
        end subroutine struct_array_items

        module recursive subroutine struct_items(n, reading)
            integer, value :: n
            logical, intent(in) :: reading
        end subroutine struct_items

        module recursive subroutine struct_items_ref(sr, reading)
            type(sref_t), intent(in) :: sr
            logical, intent(in) :: reading
        end subroutine struct_items_ref

        module integer function int_node(v) result(e)
            integer(i8), intent(in) :: v
        end function int_node

        module recursive subroutine struct_ref_var(n, sr)
            integer, value :: n
            type(sref_t), intent(out) :: sr
        end subroutine struct_ref_var

        module subroutine grow_prep()
        end subroutine grow_prep

        module logical function is_char_scalar(t)
            integer, value :: t
        end function is_char_scalar

        module recursive subroutine store_char(t, v)
            integer, value :: t
            type(val_t), intent(in) :: v
        end subroutine store_char

        module recursive subroutine substring_range(t, lo, hi)
            integer, value :: t
            integer, intent(out) :: lo, hi
        end subroutine substring_range

        module recursive subroutine substring_range_node(r, lo, hi)
            integer, value :: r
            integer, intent(out) :: lo, hi
        end subroutine substring_range_node

        module logical function in_pure()
        end function in_pure

        module logical function in_simple()
        end function in_simple

        module subroutine check_simple_ref(n)
            integer, value :: n
        end subroutine check_simple_ref

        module subroutine check_volatile_contiguous(attrs, shape, nm, dummy, pure_unit)
            integer, value :: attrs, shape
            character(*), intent(in) :: nm
            logical, intent(in) :: dummy, pure_unit
        end subroutine check_volatile_contiguous

        module function unit_name() result(s)
            character(:), allocatable :: s
        end function unit_name

        module recursive subroutine gen_sub_call(s, pid)
            integer, value :: s, pid
        end subroutine gen_sub_call

        module subroutine check_heap_target(t)
            integer, value :: t
        end subroutine check_heap_target
        module subroutine check_not_intent_in(id, association)
            integer, value :: id
            logical, intent(in), optional :: association
        end subroutine check_not_intent_in

        module subroutine gen_move_alloc(s)
            integer, value :: s
        end subroutine gen_move_alloc

        module recursive subroutine gen_call_stmt(s)
            integer, value :: s
        end subroutine gen_call_stmt

        module integer function whole_int_array(n, what, any_kind) result(arr)
            integer, value :: n
            character(*), intent(in) :: what
            logical, intent(in), optional :: any_kind
        end function whole_int_array

        module recursive subroutine set_by_call(n, which, want_real)
            integer, value :: n, which
            logical, intent(in) :: want_real
        end subroutine set_by_call

        module recursive function gen_condition(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_condition

        module recursive subroutine gen_if(s)
            integer, value :: s
        end subroutine gen_if

        module recursive subroutine gen_select(s)
            integer, value :: s
        end subroutine gen_select

        module recursive subroutine gen_where(s)
            integer, value :: s
        end subroutine gen_where

        module integer function mask_combine(rem, mk, negate, r) result(t)
            integer, value :: rem, mk, r
            logical, intent(in) :: negate
        end function mask_combine

        module recursive subroutine masked_assign(st, mask, r)
            integer, value :: st, mask, r
        end subroutine masked_assign

        module subroutine push_construct(name, loop)
            character(*), intent(in) :: name
            logical, intent(in), optional :: loop
        end subroutine push_construct

        module subroutine pop_construct(cycle_target, exit_target)
            integer, value :: cycle_target, exit_target
        end subroutine pop_construct

        module recursive subroutine gen_forall(s)
            integer, value :: s
        end subroutine gen_forall

        module recursive subroutine gen_forall_push(s)
            integer, value :: s
        end subroutine gen_forall_push

        module recursive integer function loop_nest(f, st) result(top)
            integer, value :: f, st
        end function loop_nest

        module recursive logical function depends(st, m) result(yes)
            integer, value :: st, m
        end function depends

        module recursive logical function depends_inside(f) result(yes)
            integer, value :: f
        end function depends_inside

        module recursive function base_name(n) result(name)
            integer, value :: n
            character(:), allocatable :: name
        end function base_name

        module recursive logical function refers_to(n, name, subscripts_only) result(yes)
            integer, value :: n
            character(*), intent(in) :: name
            logical, intent(in), optional :: subscripts_only
        end function refers_to

        module recursive subroutine gen_do(s)
            integer, value :: s
        end subroutine gen_do

        module recursive function numeric_operand(n, what) result(v)
            integer, value :: n
            character(*), intent(in) :: what
            type(val_t) :: v
        end function numeric_operand

        module recursive subroutine gen_loop(s)
            integer, value :: s
        end subroutine gen_loop

        module recursive subroutine gen_exit_cycle(s)
            integer, value :: s
        end subroutine gen_exit_cycle

        module recursive subroutine gen_print(s)
            integer, value :: s
        end subroutine gen_print

        module recursive subroutine gen_read(s)
            integer, value :: s
        end subroutine gen_read

        module recursive logical function is_const_scalar(n) result(yes)
            integer, value :: n
        end function is_const_scalar

        module function const_text(n, what) result(text)
            integer, value :: n
            character(*), intent(in) :: what
            character(:), allocatable :: text
        end function const_text

        module integer function io_int_var(n, what) result(slot)
            integer, value :: n
            character(*), intent(in) :: what
        end function io_int_var

        module integer function io_var(n, what, kind_words) result(slot)
            integer, value :: n
            character(*), intent(in) :: what, kind_words
        end function io_var

        module recursive subroutine gen_ioctl(s)
            integer, value :: s
        end subroutine gen_ioctl

        module recursive subroutine read_items(parent)
            integer, value :: parent
        end subroutine read_items

        module recursive subroutine read_target(n)
            integer, value :: n
        end subroutine read_target

        module recursive subroutine read_substring(n, base, r)
            integer, value :: n, base, r
        end subroutine read_substring
        module subroutine emit_read(slot, ty, deferred)
            integer, value :: slot, ty
            logical, intent(in) :: deferred
        end subroutine emit_read

        module logical function is_char_designator(n)
            integer, value :: n
        end function is_char_designator

        module recursive subroutine print_items(parent)
            integer, value :: parent
        end subroutine print_items

        module recursive subroutine print_one(item)
            integer, value :: item
        end subroutine print_one

        module recursive subroutine gen_stop(s)
            integer, value :: s
        end subroutine gen_stop

        module recursive function gen_expr(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_expr

        module recursive function gen_substring(n, id) result(v)
            integer, value :: n, id
            type(val_t) :: v
        end function gen_substring

        module recursive function substring_of(s, r) result(v)
            type(val_t), intent(in) :: s
            integer, value :: r
            type(val_t) :: v
        end function substring_of

        module integer function named(n) result(id)
            integer, value :: n
        end function named

        module function int_literal(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function int_literal

        module integer function literal_kind(suffix) result(k)
            character(*), intent(in) :: suffix
        end function literal_kind

        module function real_literal(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function real_literal

        module recursive function gen_unary(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_unary

        module function op_symbol(op) result(s)
            integer, value :: op
            character(:), allocatable :: s
        end function op_symbol

        module recursive function gen_binary(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_binary

        module recursive function complex_literal(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function complex_literal

        module recursive logical function is_const_part(n) result(yes)
            integer, value :: n
        end function is_const_part

        module function arith_vals(op, x0, y0) result(v)
            integer, value :: op
            type(val_t), intent(in) :: x0, y0
            type(val_t) :: v
        end function arith_vals

        module integer function arith_code(op, t) result(code)
            integer, value :: op, t
        end function arith_code

        module integer function compare_op(op, int_operands) result(code)
            integer, value :: op
            logical, intent(in) :: int_operands
        end function compare_op

        module integer function arith_op(op, int_operands) result(code)
            integer, value :: op
            logical, intent(in) :: int_operands
        end function arith_op

        module function gen_power(x0, y0) result(v)
            type(val_t), intent(in) :: x0, y0
            type(val_t) :: v
        end function gen_power

        module logical function is_elemental(name)
            character(*), intent(in) :: name
        end function is_elemental

        module logical function is_array_intrinsic(name)
            character(*), intent(in) :: name
        end function is_array_intrinsic

        module subroutine match_args(n, dummies, actual, user, constructor)
            integer, value :: n
            character(*), intent(in) :: dummies(:)
            integer, intent(out) :: actual(:)
            logical, intent(in), optional :: user, constructor
        end subroutine match_args

        module recursive subroutine array_args(n, actual)
            integer, value :: n
            integer, intent(out) :: actual(6)
        end subroutine array_args

        module logical function optional_element(k, pid, i) result(yes)
            integer, value :: k, pid, i
        end function optional_element

        module recursive logical function changes_dummy(fn, dn, direct) result(yes)
            integer, value :: fn
            character(*), intent(in) :: dn
            logical, intent(in), optional :: direct
        end function changes_dummy

        module integer function complex_real_actual(k, pid, j) result(aid)
            integer, value :: k, pid, j
        end function complex_real_actual

        module integer function complex_real_temp(k, aid, pid, j, back) result(t)
            integer, value :: k, aid, pid, j
            logical, intent(in) :: back
        end function complex_real_temp

        module logical function has_body(f) result(yes)
            integer, value :: f
        end function has_body

        module logical function dummy_unchanged(pid, i, direct, seen_only) result(yes)
            integer, value :: pid, i
            logical, intent(in), optional :: direct, seen_only
        end function dummy_unchanged

        module subroutine fix_forward_interfaces()
        end subroutine fix_forward_interfaces

        module subroutine pend_common(s)
            integer, value :: s
        end subroutine pend_common

        module subroutine apply_commons()
        end subroutine apply_commons

        module subroutine shadow_externals(f)
            integer, value :: f
        end subroutine shadow_externals

        module subroutine note_ptr_inits(s, is_mod)
            integer, value :: s
            logical, intent(in) :: is_mod
        end subroutine note_ptr_inits

        module subroutine flush_ptr_inits()
        end subroutine flush_ptr_inits

        module subroutine check_forward_types()
        end subroutine check_forward_types

        module subroutine module_ptr_inits()
        end subroutine module_ptr_inits

        module integer function walk_begin() result(k)
        end function walk_begin

        module logical function walk_seen(k, n) result(yes)
            integer, value :: k, n
        end function walk_seen

        module subroutine walk_end(k)
            integer, value :: k
        end subroutine walk_end

        module subroutine find_sequenced_commons(root)
            integer, value :: root
        end subroutine find_sequenced_commons
        module integer function sequenced(b) result(k)
            character(*), intent(in) :: b
        end function sequenced
        module integer function storage_units(x, ty) result(u)
            integer, value :: x, ty
        end function storage_units
        module subroutine const_shape(x, id, lo, ext)
            integer, value :: x, id
            integer(i8), intent(out) :: lo(MAX_RANK), ext(MAX_RANK)
        end subroutine const_shape
        module subroutine seq_place(x, id, b, off, n, lo, ext)
            integer, value :: x, id, b
            integer(i8), value :: off, n
            integer(i8), intent(in) :: lo(MAX_RANK), ext(MAX_RANK)
        end subroutine seq_place
        module subroutine pend_equivalence(s)
            integer, value :: s
        end subroutine pend_equivalence
        module subroutine gen_equivalence(s)
            integer, value :: s
        end subroutine gen_equivalence

        module recursive logical function where_depends(w, m) result(yes)
            integer, value :: w, m
        end function where_depends

        module recursive integer function canon_expr(e) result(r)
            integer, value :: e
        end function canon_expr

        module logical function generic_intrinsic(n) result(yes)
            integer, value :: n
        end function generic_intrinsic

        module recursive integer function rank_of(n) result(r)
            integer, value :: n
        end function rank_of

        module integer function conform_rank(r1, r2, n) result(r)
            integer, value :: r1, r2, n
        end function conform_rank

        module recursive integer function intrinsic_rank(n) result(r)
            integer, value :: n
        end function intrinsic_rank

        module recursive integer function static_size(n) result(r)
            integer, value :: n
        end function static_size

        module logical function is_leaf(n)
            integer, value :: n
        end function is_leaf

        module subroutine push_leaf(a)
            integer, value :: a
        end subroutine push_leaf

        module subroutine record_prep(n, lid, what, v)
            integer, value :: n, lid, what
            type(val_t), intent(in) :: v
        end subroutine record_prep

        module recursive subroutine prepare(n, lid)
            integer, value :: n, lid
        end subroutine prepare

        module subroutine emit_conforms(base)
            integer, value :: base
        end subroutine emit_conforms

        module integer function new_temp_array(rank, ty) result(t)
            integer, value :: rank, ty
        end function new_temp_array

        module subroutine set_array_type(t, ty)
            integer, value :: t, ty
        end subroutine set_array_type

        module subroutine loop_open(src, lid, lp)
            integer, value :: src, lid
            type(loop_t), intent(out) :: lp
        end subroutine loop_open

        module subroutine loop_close(lp)
            type(loop_t), intent(in) :: lp
        end subroutine loop_close

        module integer function mov_op(ty)
            integer, value :: ty
        end function mov_op

        module function logical_const(value) result(v)
            logical, intent(in) :: value
            type(val_t) :: v
        end function logical_const

        module subroutine check_assignable(vty, ty, name)
            integer, value :: vty, ty
            character(*), intent(in) :: name
        end subroutine check_assignable

        module recursive function gen_array(n, want) result(av)
            integer, value :: n, want
            type(val_t) :: av
        end function gen_array

        module recursive function gen_leaf(n) result(av)
            integer, value :: n
            type(val_t) :: av
        end function gen_leaf

        module recursive function gen_elemental(n) result(av)
            integer, value :: n
            type(val_t) :: av
        end function gen_elemental

        module recursive function convert_array(av, want) result(r)
            type(val_t), intent(in) :: av
            integer, value :: want
            type(val_t) :: r
        end function convert_array

        module recursive subroutine assign_whole_array(arr, ty, rank, is_alloc, rhs, name)
            integer, value :: arr, ty, rank, rhs
            logical, intent(in) :: is_alloc
            character(*), intent(in) :: name
        end subroutine assign_whole_array

        module function fit_to_array(v, id) result(r)
            type(val_t), intent(in) :: v
            integer, value :: id
            type(val_t) :: r
        end function fit_to_array
        module logical function fitted_elements(id) result(yes)
            integer, value :: id
        end function fitted_elements
        module recursive subroutine store_element(t, id, rhs)
            integer, value :: t, id, rhs
        end subroutine store_element

        module recursive subroutine store_section(t, id, rhs)
            integer, value :: t, id, rhs
        end subroutine store_section

        module recursive integer function copy_source(rhs, dest) result(src)
            integer, value :: rhs, dest
        end function copy_source

        module logical function own_result(id) result(yes)
            integer, value :: id
        end function own_result

        module integer function convert_keeping(av, from, want) result(t)
            integer, value :: av, from, want
        end function convert_keeping

        module subroutine store_copy(id, src)
            integer, value :: id, src
        end subroutine store_copy

        module recursive function eval_subscripts(n, id) result(ss)
            integer, value :: n, id
            type(subs_t) :: ss
        end function eval_subscripts

        module subroutine check_subscript_count(n, id)
            integer, value :: n, id
        end subroutine check_subscript_count

        module recursive integer function optional_subscript(n) result(slot)
            integer, value :: n
        end function optional_subscript

        module recursive integer function int_subscript(n) result(slot)
            integer, value :: n
        end function int_subscript

        module subroutine emit_section(arr, ss)
            integer, value :: arr
            type(subs_t), intent(in) :: ss
        end subroutine emit_section

        module recursive function gen_section_value(n, id) result(av)
            integer, value :: n, id
            type(val_t) :: av
        end function gen_section_value

        module recursive integer function gen_index(n, id) result(idx)
            integer, value :: n, id
        end function gen_index

        module recursive function gen_element(n, id) result(v)
            integer, value :: n, id
            type(val_t) :: v
        end function gen_element

        module integer function base_type(base, kexpr) result(ty)
            integer, value :: base, kexpr
        end function base_type

        module recursive function gen_constructor(n) result(av)
            integer, value :: n
            type(val_t) :: av
        end function gen_constructor

        module recursive subroutine cons_items(parent, t, ty, typed)
            integer, value :: parent, t
            integer, intent(inout) :: ty
            logical, intent(in) :: typed
        end subroutine cons_items

        module recursive subroutine gen_implied_do(n, mode, t, ty, typed)
            integer, value :: n, mode, t
            integer, intent(inout) :: ty
            logical, intent(in) :: typed
        end subroutine gen_implied_do

        module recursive subroutine gen_allocate(s)
            integer, value :: s
        end subroutine gen_allocate

        module recursive function transfer_array(n, actual, one) result(av)
            integer, intent(in) :: n, actual(:)
            logical, intent(in) :: one
            type(val_t) :: av
        end function transfer_array

        module recursive function gen_array_intrinsic_scalar(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_array_intrinsic_scalar

        module recursive integer function section_shape(arg) result(t)
            integer, value :: arg
        end function section_shape

        module recursive function array_inquiry(name, arg, dnode) result(v)
            character(*), intent(in) :: name
            integer, value :: arg, dnode
            type(val_t) :: v
        end function array_inquiry

        module recursive function gen_reduction(name, src, mask) result(acc)
            character(*), intent(in) :: name
            integer, value :: src, mask
            type(val_t) :: acc
        end function gen_reduction

        module function extreme(ty, lowest) result(v)
            integer, value :: ty
            logical, intent(in) :: lowest
            type(val_t) :: v
        end function extreme

        module recursive subroutine gen_location(name, src, mask, bi, first, value, back_node)
            character(*), intent(in) :: name
            integer, value :: src, mask
            type(val_t), intent(out) :: bi
            integer, intent(out) :: first
            integer, intent(in), optional :: value, back_node
        end subroutine gen_location

        module recursive function gen_dot_product(a, b) result(acc)
            integer, value :: a, b
            type(val_t) :: acc
        end function gen_dot_product

        module function identity(ty, v) result(c)
            integer, value :: ty, v
            type(val_t) :: c
        end function identity

        module recursive function masked_values(a, mask, fill) result(r)
            type(val_t), intent(in) :: a, fill
            integer, value :: mask
            type(val_t) :: r
        end function masked_values

        module recursive function gen_pack(n, src, mask, vector) result(av)
            integer, value :: n, src, mask, vector
            type(val_t) :: av
        end function gen_pack

        module recursive function gen_unpack(n, vector, mask, field) result(av)
            integer, value :: n, vector, mask, field
            type(val_t) :: av
        end function gen_unpack

        module recursive function spread_scalar(n, source, dimn, ncopies) result(av)
            integer, value :: n, source, dimn, ncopies
            type(val_t) :: av
        end function spread_scalar

        module integer function transpose_of(n) result(m)
            integer, value :: n
        end function transpose_of
        module recursive function gen_array_intrinsic_array(n) result(av)
            integer, value :: n
            type(val_t) :: av
        end function gen_array_intrinsic_array

        module recursive function gen_call(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_call

        module recursive function gen_merge(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_merge

        module logical function is_char_intrinsic(name)
            character(*), intent(in) :: name
        end function is_char_intrinsic

        module recursive function gen_char_intrinsic(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_char_intrinsic

        module recursive function gen_storage_size(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_storage_size

        module recursive function gen_type_inquiry(n) result(v)
            integer, value :: n
            type(val_t) :: v
        end function gen_type_inquiry

        module subroutine scalar_layout(ty, clen, bytes, align)
            integer, value :: ty, clen
            integer(i8), intent(out) :: bytes, align
        end subroutine scalar_layout

        module recursive subroutine type_layout(dt, bytes, align)
            integer, value :: dt
            integer(i8), intent(out) :: bytes, align
        end subroutine type_layout

        module recursive integer function value_type(a) result(t)
            integer, value :: a
        end function value_type

        module integer function arg_type(a) result(t)
            integer, value :: a
        end function arg_type

        module recursive function inquiry(name, t) result(v)
            character(*), intent(in) :: name
            integer, value :: t
            type(val_t) :: v
        end function inquiry
    end interface

end module sf_compiler
