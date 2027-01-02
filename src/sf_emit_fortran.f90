! SPDX-License-Identifier: MIT
!> The Fortran backend: Fortran source from the typed tree (see sf_typing),
!> for an external compiler (gfortran by default) to build an executable.
!>
!> Each unit the typing pass accepts (the main program, an external or module
!> procedure, a module's specification part) is printed from the tree; any
!> other unit is copied from the source text as written, so every program
!> sfort accepts can be compiled while the translated subset grows. The
!> emitter only prints: semantic decisions belong to the typing pass (and,
!> for later backends, to lowering passes), so that another backend can
!> replace this one.
module sf_emit_fortran
    use sf_base, only: i8, int_str, lower, local_line
    use sf_std, only: STANDARD_FUNCTIONS
    use sf_gnu, only: gnu_function
    use sf_ast
    use sf_typing
    use sf_source_info, only: ENV_NAMES
    use sf_unused, only: unused_locals, block_scopes, data_only_locals
    implicit none
    private
    public :: emit_fortran, expr_text, dump_types, external_modules, keep_unused, use_specifics, keep_goto, keep_common, keep_if_chains, &
              keep_sections, keep_allocates, keep_blank_writes, keep_intrinsic_args, &
              partial_head, partial_tail
    public :: keep_external, module_name_opt, lib_module_t, lib_modules, use_interfaces, no_pure, intent_level, proc_iface_level, inone_external, elemental_level, join_elements, &
              default_private, keep_rules, keep_specific, keep_results, share_constants, named_constants, rename_intrinsics, &
              sentence_comments, no_comments, spaced_products, simple_notes, &
              keep_stmt_fns, error_stop, one_line_ifs, keep_relations, assumed_shape, shape_wrappers, callback_assumed, newunit_level

    !> Modules of gfortran module files: their stubs are not written, since
    !> gfortran uses the real modules.
    character(len=63), allocatable :: external_modules(:)

    character(:), allocatable :: out, src_text
    !> The text of the units written before the one being written (out),
    !> in its first nwritten characters: out holds one unit at a time, as
    !> appending to a string copies it (flush_out).
    character(:), allocatable :: written
    integer :: nwritten = 0
    integer, allocatable :: line_start(:)
    integer :: nlines = 0, depth = 0
    !> The labels some statement of the file branches to (GO TO, arithmetic
    !> IF, ERR=, END=, EOR= of any I/O statement): only those are written (a DO's label is not,
    !> its loop written with END DO).
    logical, allocatable :: label_used(:)
    !> The unit being written (for the kinds of what the backend declares),
    !> and the names of modules that what it writes needs, as |module:name|
    !> (ISO_FORTRAN_ENV kinds, the ordinals of enumerators): a USE of them
    !> is added after the unit's own (add_uses).
    integer :: cur_u = 0
    character(:), allocatable :: use_need
    !> Those a USE gave the unit or its hosts, and |module:*| for a module
    !> used whole (an internal or module procedure needs no USE for them).
    character(:), allocatable :: use_seen
    !> For --verbose: what was translated and what copied, and why.
    character(:), allocatable :: report
    !> Submodules of modules copied as written, copied at the end (a
    !> submodule may use a module that comes after its ancestor).
    integer, allocatable :: pending_subs(:)

    !> Operator precedences, lowest first (see prec).
    integer, parameter :: P_DEFINED = 0, P_EQV = 1, P_OR = 2, P_AND = 3, P_NOT = 4, P_REL = 5, &
                          P_CONCAT = 6, P_ADD = 7, P_MUL = 8, P_POW = 9, P_UDEF = 10, P_PRIMARY = 11

    !> Statements are wrapped with "&" continuations to stay within the
    !> standard's 132 columns.
    integer, parameter :: WRAP = 100

    !> Lowerings of features that gfortran lacks (or gets wrong) into ones it
    !> has:
    !> - An enumeration type (F2023) becomes a derived type with one INTEGER
    !>   component, in a generated module (enum_mod) used where it was
    !>   declared; INT, HUGE, NEXT, PREVIOUS and the relational operators
    !>   become generic interfaces of elemental procedures there, and SELECT
    !>   CASE on one selects by ordinal.
    !> - A VALUE array dummy (F2008) becomes an INTENT(IN) one and a local
    !>   copy, "sfort_" and its name, which the executable part uses.
    !> - x = t(..., m, ...) with m an unallocated ALLOCATABLE variable for an
    !>   ALLOCATABLE component: m is assigned after, if allocated (moved).
    type :: str_t
        character(:), allocatable :: s
    end type str_t
    !> - A variable a DATA statement gives its whole value (one set, every
    !>   value a literal) becomes a named constant when nothing in its unit
    !>   (or the unit's internal procedures) can define it, else a variable
    !>   with that value as its initializer (which implies SAVE, as DATA
    !>   does); in a module only the latter, as other units may define it.
    !>   The DATA set is then left out. (find_data_inits; dinits for the unit
    !>   being written, dsets the DATA sets left out.)
    type :: dinit_t
        character(:), allocatable :: name, init
        !> Its declaration, or 0 for a name typed implicitly.
        integer :: decl = 0
        logical :: param = .false.
        !> A variable of a procedure: written with SAVE, which its value
        !> gives it anyway (save_inits).
        logical :: save = .false.
    end type dinit_t
    type(dinit_t), allocatable :: dinits(:)
    integer, allocatable :: dsets(:)
    !> - A scalar that EQUIVALENCE makes a second name of another variable
    !>   or array element of the same type, EQUIVALENCE (KEXIT, IOP17), is
    !>   written as an associate name, ASSOCIATE (kexit => iop17), around
    !>   the unit's executable part, without its declaration or the group:
    !>   the unit's aliases (alias_name, the anchor's text, the group), and
    !>   whether the ASSOCIATE is open.
    type(str_t), allocatable :: alias_name(:), alias_text(:)
    integer, allocatable :: alias_group(:)
    logical :: aliases_open = .false.
    integer, allocatable :: enum_node(:), enum_host(:)
    type(str_t), allocatable :: enum_mod(:)
    !> (copy_unit: the lines of TYPEOF and CLASSOF declarations, rewritten.)
    integer, allocatable :: typeof_line(:)
    type(str_t), allocatable :: typeof_text(:)
    integer :: nenum = 0
    !> In a module's specification part; its generic names made PUBLIC.
    logical :: in_module = .false., enum_public_done = .false.
    !> VALUE arrays of the procedures being emitted (innermost last): the
    !> dummy's N_DECL and entity; renamed once active (the executable part).
    integer, allocatable :: val_decl(:), val_ent(:)
    logical, allocatable :: val_active(:)
    integer :: nval = 0
    logical :: no_rename = .false.
    !> Units left out of the output because nothing kept refers to them
    !> (external procedures, modules and module procedures), unless
    !> --keep-unused; pruned_names: the names of such module procedures, for
    !> the PUBLIC and PRIVATE lists.
    logical :: keep_unused = .false.
    !> `--keep-goto`: GO TO statements, arithmetic IFs and computed GO TOs as
    !> written, not restructured into DO, IF and SELECT CASE constructs.
    logical :: keep_goto = .false.
    !> `--keep-if-chains`: IF constructs that test one variable against
    !> constants as written, not as SELECT CASE (select_chain).
    logical :: keep_if_chains = .false.
    !> `--keep-sections`: a section of a whole array, x(1:n) of x(n), as
    !> written, not as the array (whole_section).
    logical :: keep_sections = .false.
    !> `--keep-intrinsic-args`: arguments of intrinsic procedures as written,
    !> not with the keywords dim=, kind=, mask=, back=, ncopies= and the like
    !> after the first ones (intrinsic_keyword).
    logical :: keep_intrinsic_args = .false.
    !> `--keep-allocates`: successive ALLOCATE (DEALLOCATE) statements as
    !> written, not as one (stmt_run).
    logical :: keep_allocates = .false.
    !> `--keep-blank-writes`: WRITEs of an empty line before or after a
    !> formatted WRITE as written, not as / in its format (stmt_run).
    logical :: keep_blank_writes = .false.
    !> Writing the string of a substring, c(1:n)(2:3): its section stays.
    logical :: in_substr = .false.
    !> `--partial`: the units sfort rejects, as written: modules (head),
    !> written before the rest, and others (tail), after it (with_partial).
    character(:), allocatable :: partial_head, partial_tail
    !> `--keep-common`: COMMON blocks as written, not as modules.
    logical :: keep_common = .false.
    !> `--keep-external`: external procedures as written, not as the
    !> procedures of one module (plan_proc_module); `--module-name`: that
    !> module's name, instead of the first file's base name and _procs.
    logical :: keep_external = .false.
    character(:), allocatable :: module_name_opt
    !> `--library-module NAME=FILE`: a source file whose external procedures
    !> a module NAME gives (written by another run, with --module-name): its
    !> units, lines first to last of the joined source, are left out, and
    !> the units calling its procedures USE the module for them.
    type :: lib_module_t
        character(:), allocatable :: name
        integer :: first = 0, last = -1
    end type lib_module_t
    type(lib_module_t), allocatable :: lib_modules(:)
    !> `--interfaces`: the external procedures stay external, and the module
    !> (named with _interfaces) holds an interface body for each, which the
    !> units calling them USE: the interface bodies (iface_text) are made
    !> from the text written for each procedure, and put in the output at
    !> iface_at, where the module goes.
    logical :: use_interfaces = .false.
    !> `--implicit-none=`: whether IMPLICIT NONE is written as IMPLICIT NONE
    !> (TYPE, EXTERNAL) (F2018; the default), which requires EXTERNAL for
    !> each procedure referenced without an interface (put_externals), or
    !> as IMPLICIT NONE (type).
    logical :: inone_external = .true.
    !> The names the unit being written has declared EXTERNAL so far (its
    !> implicit declarations), as |a|b|.
    character(:), allocatable :: ext_written
    !> How many units, procedures and interfaces were left out as never
    !> referenced (note_omitted): said once, in the header.
    integer :: omit_count = 0
    !> The unit stmts_define is looking at (for keeps_arg), or 0.
    integer :: def_unit = 0
    !> `--procedure-interfaces=`: which dummy procedures of the module's
    !> procedures are declared PROCEDURE(name) with an abstract interface
    !> (plan_proc_ifaces): 0 none; 1 (the default) those the file passes
    !> only its own procedures to, all with the same characteristics; 2 also
    !> those no call of the file reaches, from how they are called (a PURE
    !> interface); 3 (functions) instead only those of them called as
    !> functions, by an interface that is not PURE, every argument
    !> INTENT(IN), so that a caller may pass any function with arguments of
    !> those types declared INTENT(IN) (a library's users: INTENT is a
    !> characteristic the procedure passed must match, purity is not, F2018
    !> 15.5.2.9).
    integer :: proc_iface_level = 1
    !> `--callback-shape=assumed`: at --procedure-interfaces=functions, an
    !> array a library passes a dummy procedure whose bounds are not among
    !> the call's arguments (call f(t, y, dy) with y(n)) is an assumed-shape
    !> dummy of its interface, y(:), and the program's procedures passed to
    !> it declare theirs so (cb_shapes), instead of the dummy procedure
    !> staying EXTERNAL.
    logical :: callback_assumed = .false.
    !> How deep onward_agree is in the dummies passed on.
    integer :: iface_depth = 0
    !> The program's procedures whose array dummies take assumed shape from
    !> a library's interface (plan_lib_callbacks): 'a' per such dummy.
    type(str_t), allocatable :: cb_shapes(:)
    !> The file's root (its units), for assumed_iface's search of a
    !> library procedure that fits an interface.
    integer :: iface_root = 0
    !> A dummy procedure given an abstract interface: the procedure (node),
    !> the dummy's position, the interface (index of aifaces).
    type :: pdum_t
        integer :: p = 0, j = 0, iface = 0
    end type pdum_t
    !> An abstract interface: its name, the characteristics it states
    !> (key), its text for one assumed (with "@@" for the name), else the
    !> procedures of the file passed for it (srcs), the first its model.
    type :: aiface_t
        character(:), allocatable :: name, key, text
        integer, allocatable :: srcs(:)
        logical :: pure = .false., assumed = .false.
    end type aiface_t
    type(pdum_t), allocatable :: pdums(:)
    type(aiface_t), allocatable :: aifaces(:)
    !> By procedure of the file (node): the INTENTs its dummies take from
    !> the interface a library (--library-module) assumed for the dummy
    !> procedure it is passed to (plan_lib_callbacks), a digit per dummy (1
    !> IN, 3 INOUT, 0 its own), or unallocated.
    type(str_t), allocatable :: cb_intents(:)
    !> The text written for each procedure of the module (by node), the
    !> model of the abstract interfaces; where those go in the output.
    type(str_t), allocatable :: member_text(:)
    integer :: absi_at = -1
    !> `--no-pure`: no procedure declared PURE that is not so in the source.
    !> By default an external procedure is (plan_pure) where nothing in it
    !> keeps it from being, so that gfortran checks that it has no side
    !> effects, and its callers can rely on that; by node.
    logical :: no_pure = .false.
    !> Whether the external procedures that could be SIMPLE (F2023) get a
    !> comment saying so on their first line (`--simple=comment`;
    !> make_simple, plan_simple): no compiler accepts SIMPLE yet.
    logical :: simple_notes = .false.
    !> Whether statement functions stay as written (`--keep-statement-functions`);
    !> else each becomes an internal function of its unit (put_stmt_fns),
    !> but in an internal procedure, which cannot have one (internal_depth:
    !> how many internal procedures enclose the unit being written).
    logical :: keep_stmt_fns = .false.
    !> Whether a STOP outside the main program becomes ERROR STOP
    !> (`--error-stop`, plan_error_stop), the constant message written just
    !> before it its code (stop_msg); the statements folded so, dropped.
    logical :: error_stop = .false.
    type(str_t), allocatable :: stop_msg(:)
    logical, allocatable :: dropped(:)
    integer :: internal_depth = 0
    logical, allocatable :: make_simple(:)
    !> `--intents=`: the INTENTs the backend gives dummies that have none: 0
    !> none, 1 those it is sure of (IN, OUT, and INOUT where every call
    !> changes the dummy), 2 (the default) also INOUT for one changed only
    !> sometimes, unless a call of the file passes it a value that cannot be
    !> changed (dummy_maybe_inout), 3 also that INOUT in a library, whose
    !> users' calls are not seen.
    integer :: intent_level = 2
    !> Whether the file has a main program, so that its calls are all the
    !> calls there are; a library's (no main program) are not, and the INTENT
    !> of a dummy changed only sometimes is then not assumed (intent_for).
    logical :: whole_program = .true.
    logical, allocatable :: make_pure(:)
    !> `--elemental=`: external procedures declared ELEMENTAL where they may
    !> be (plan_elemental): 0 none (the default), 1 those also PURE (as PURE
    !> ELEMENTAL), 2 also the others (as IMPURE ELEMENTAL).
    integer :: elemental_level = 0
    !> Whether what was written uses dp of the module sfort_kinds, which
    !> then comes first (with_kinds).
    logical :: kinds_used = .false.
    !> The USEs the prefix of the procedure being written needs (its kinds),
    !> for its body.
    character(:), allocatable :: head_need
    !> The procedure of the module of procedures being written, which has
    !> the module's IMPLICIT NONE rather than its own (0 for none).
    integer :: pm_member = 0
    !> Joining declarations (put): the run of declaration lines last written
    !> (nothing else between or after them), each with its key (the
    !> indentation and text before " :: ") and the names it declares
    !> ('|a|b|'); run_ordered where the run is the components of a type,
    !> whose order is kept; no_join while a statement with a trailing
    !> comment is written.
    type(str_t), allocatable :: run_lines(:), run_keys(:), run_names(:)
    !> Where the declarations of the unit being written start in out (after
    !> its USE and IMPLICIT statements and the comments describing it), for
    !> order_spec.
    integer :: spec_from = -1
    logical :: run_ordered = .false.
    logical :: no_join = .false.
    !> The longest line declarations are joined into.
    integer, parameter :: JOIN_WIDTH = 100
    !> Whether runs of assignments to consecutive elements of an array are
    !> written as one array assignment (element_run;
    !> `--keep-element-assignments` turns it off).
    logical :: join_elements = .true.
    !> Whether modules are written PRIVATE by default, with PUBLIC for what
    !> other units need (put_access, with_access; `--no-private` turns it
    !> off).
    logical :: default_private = .true.
    !> Whether comment lines with no letter or digit (!-------) are kept
    !> (`--keep-rule-comments`); else they go as lines of only "!" do.
    logical :: keep_rules = .false.
    !> Whether specific names of intrinsics (FLOAT, DSQRT, AMAX1) are kept
    !> (`--keep-specific-names`); else their generics are written.
    logical :: keep_specific = .false.
    !> Whether a function without RESULT is written as written
    !> (`--keep-function-results`); else with RESULT(name_res), its type
    !> declared after its dummies (emit_procedure).
    logical :: keep_results = .false.
    !> Whether named constants that several procedures and programs define
    !> alike are defined once, in a module sfort_constants they USE
    !> (`--share-constants`, with_constants); they are reported either way.
    logical :: share_constants = .false.
    !> Local variables given a value once by an assignment beginning the
    !> executable part, that nothing changes, written as named constants
    !> (lead_constants), and those given it by an initializer even where
    !> folding could change a result (init_constants, fold_risky). Not the
    !> default: gfortran evaluates expressions of named constants as it
    !> compiles, which can differ from evaluating them at run time (a last
    !> digit of a math function, an INTEGER overflow refused).
    logical :: named_constants = .false.
    !> Whether a variable or named constant of a program or procedure that
    !> has the name of an intrinsic function (SUM, INDEX) is renamed, sum_
    !> (`--rename-intrinsic-names`, intrinsic_clashes); else it is reported.
    logical :: rename_intrinsics = .false.
    !> Whether comments in capitals only are written in sentence case
    !> (`--sentence-case-comments`, cased); cap_next, whether the next
    !> comment line starts a sentence (a paragraph's first line, or after
    !> one ending with "."), and cmt_end, where the last comment line ended
    !> in out.
    logical :: sentence_comments = .false.
    !> Whether the source's comments are left out (`--no-comments`), but for
    !> directives (!$omp, !dir$), which change what a compiler does.
    logical :: no_comments = .false.
    !> Whether a product at the top of a statement's expression (the whole
    !> of a right side, a condition's operand, an output item; not inside
    !> an argument or subscript) with a factor in parentheses or a
    !> function reference has blanks around its * and / (`--tight-products`
    !> to not): r = b * (1.0 + g(b)) * exp(b*log(z)). in_operand: whether
    !> the expression being written is an operand of an operator; in_chain,
    !> a factor of a product being spaced.
    logical :: spaced_products = .true.
    !> Whether an IF construct with no ELSE whose body is one statement is
    !> written as an IF statement (unless `--keep-if-constructs`), as IF (c) statement,
    !> where that is one line and the statement may be the action of an
    !> IF statement (not another IF statement, nor a construct).
    logical :: one_line_ifs = .true.
    !> `--keep-relations`: a relation with a constant on the left, 0.0 < m,
    !> written as in the source rather than as m > 0.0.
    logical :: keep_relations = .false.
    !> While the initializer of a kind, kind(1d0) or kind((1d0, 1d0)), is
    !> written: its double-precision literals stay as written.
    logical :: in_kind_def = .false.
    !> `--assumed-shape`: explicit-shape dummies of the procedures of the
    !> module that every call passes a whole array (assumable_dummy)
    !> declared assumed shape, x(:) for x(n).
    logical :: assumed_shape = .false.
    !> `--assumed-shape-wrappers`: after the module of procedures, a module
    !> <module>_as with a wrapper of each procedure with explicit-shape
    !> dummies taking them assumed shape (wrapper_module).
    logical :: shape_wrappers = .false.
    !> While a wrapper's declarations are written: the dummies declared
    !> assumed shape, '|x|y|'.
    character(:), allocatable :: wrap_arrays
    !> While wrapper_module writes the wrappers.
    logical :: in_wrapper = .false.
    !> The relations of the .AND. or .OR. being written that form a range,
    !> 0.0 < t .and. t < 1.0, kept as written.
    integer :: keep_rel(2) = 0
    !> `--newunit`: 1 to open files with NEWUNIT= in place of a free-unit
    !> search (plan_newunits); 0 not to.
    integer :: newunit_level = 0
    logical :: in_operand = .false., in_chain = .false.
    logical :: cap_next = .true.
    integer :: cmt_end = -1
    !> The function being written gets a RESULT: its name (which names the
    !> result in its text until result_named renames it), and the
    !> declaration its prefix's type becomes (emit_implicit puts it).
    character(:), allocatable :: res_name, res_decl
    !> The functions given a RESULT, and its name ('|node=name|'), for
    !> their interface bodies.
    character(:), allocatable :: res_map
    !> The source in lower case, to find names no unit uses (fresh_name).
    character(:), allocatable :: lower_src
    !> The modules the backend makes (of procedures, of COMMON, of
    !> interfaces), for with_access: name, and the procedures that are
    !> public whatever uses them ('|a|b|': all, in library mode or for
    !> interfaces).
    type(str_t), allocatable :: gm_name(:), gm_all(:)
    !> Whether the module being written is PRIVATE by default (then no
    !> private :: dp, private_kinds).
    logical :: mod_private = .false.
    !> The procedures plan_elemental makes ELEMENTAL (by node).
    logical, allocatable :: make_elemental(:)
    type(str_t), allocatable :: iface_text(:)
    !> The module of the file's external procedures (plan_proc_module), ''
    !> for none: each procedure in it (in_pmod, by node), and a hash table of
    !> their nodes by name (pm_slot). Its users (the main program and the
    !> external procedures left out of it) USE it for the procedures they
    !> refer to.
    character(:), allocatable :: pmod
    logical, allocatable :: in_pmod(:)
    integer, allocatable :: pm_slot(:)
    !> By unit of the file (pm_unit): for one outside the module, the
    !> procedures of the module it refers to; for one in it, the intrinsic
    !> procedures it refers to that have the names of procedures of the
    !> module (declared INTRINSIC there). Each as |name|.
    integer, allocatable :: pm_unit(:)
    type(str_t), allocatable :: pm_need(:)
    !> The units of library files (lib_modules), by node: the library's
    !> index, else 0; by unit of the file and library, the library's
    !> procedures the unit refers to (|name|), which it USEs.
    integer, allocatable :: lib_of(:)
    type(str_t), allocatable :: lib_need(:, :)
    !> The COMMON blocks written as modules (plan_commons): a block whose
    !> every unit lays it out alike (objects of the same intrinsic types and
    !> constant shapes, in order) becomes module common_NAME declaring the
    !> objects by the names of the first unit, and each unit's COMMON
    !> statement a USE of it renaming them to its own names. By block: its
    !> name, its layout, the module's declarations (one a line, ending in
    !> a new line), the objects' names in the module, the ISO_FORTRAN_ENV
    !> constants they need (|name|), and whether it is written so.
    type(str_t), allocatable :: cb_name(:), cb_layout(:), cb_decls(:), cb_iso(:)
    type(str_t), allocatable :: cb_vars(:)
    logical, allocatable :: cb_ok(:)
    !> The initial values BLOCK DATA gives objects of such blocks: the
    !> block, the object's position in it, the value as an initializer.
    integer, allocatable :: ci_block(:), ci_pos(:)
    type(str_t), allocatable :: ci_text(:)
    !> While BLOCK DATA is examined (block_data_values): DATA objects in
    !> COMMON may be initialized (whole_candidate), with bounds of named
    !> constants.
    logical :: data_in_common = .false.
    !> By node: for a group of a COMMON statement (an N_ARGLIST), the block
    !> written as a module (0: none); for an entity of a declaration, 1 when
    !> it declares an object of such a block (and is left out).
    integer, allocatable :: cm_of(:)
    !> The node each node is a kid of (0: none), and its index there.
    integer, allocatable :: up(:), pos(:)
    !> The label references of the program (find_used_labels): the label,
    !> the node that refers to it, that node's unit (0: not known), and
    !> whether a construct written in place of GO TOs replaced it; by label,
    !> the first (first_ref) and the next (next_ref).
    integer, allocatable :: ref_lab(:), ref_node(:), ref_unit(:), first_ref(:), next_ref(:)
    logical, allocatable :: ref_done(:)
    integer :: nref = 0
    !> The first node of the tree being written: those before are the tree
    !> the bytecode compiler took (the source is parsed again for the
    !> backend), whose references are not the program's.
    integer :: fresh_start = 1
    !> What each GO TO the restructuring replaced is written as; for one
    !> written as CYCLE or EXIT by loop_jumps, the DO construct it belongs
    !> to (goto_loop; 0 for the innermost around it, as loop_pattern's).
    integer, allocatable :: goto_as(:), goto_loop(:)
    integer, parameter :: GOTO_KEPT = 0, GOTO_DROPPED = 1, GOTO_CYCLE = 2, GOTO_EXIT = 3, GOTO_MOVED = 4
    !> The comments of the source are kept: cmt_last is the last source line
    !> whose comments are written (or dropped), trail_line the last whose
    !> trailing comment is.
    integer :: cmt_last = 0, trail_line = 0
    !> The blocks of statements move_blocks moved to the GO TO leading to
    !> them: the source lines of each, its comments and statements
    !> (mv_lo..mv_hi), whether it is written yet, and those being written
    !> (mv_stack), with cmt_last before each (mv_saved). A comment of a
    !> moved block is written with it (comments_before), each once
    !> (cmt_done).
    integer, allocatable :: mv_lo(:), mv_hi(:), mv_stack(:), mv_saved(:)
    logical, allocatable :: mv_entered(:), cmt_done(:)
    !> Statements copy_tails wrote at several GO TOs (shared), and those
    !> written once already (copy_written), whose comments are not written again.
    logical, allocatable :: shared(:), copy_written(:)
    integer :: nmv = 0, nmv_stack = 0
    logical, allocatable :: pruned(:)
    type(str_t), allocatable :: pruned_names(:)
    !> The declared entities and derived types of modules left out as never
    !> referenced, as "module:name" (for the module's PUBLIC and PRIVATE
    !> lists).
    type(str_t), allocatable :: pruned_ents(:)
    !> `--specifics`: references to generic procedures and operators of the
    !> translated modules are written as references to the specific
    !> procedures they resolve to (spec_ok, by node), where the referencing
    !> unit has the module (is in it, or USEs it, or its module does). A
    !> generic interface left with no reference is then left out (replaced,
    !> by node; replaced_keys, "module:generic"); the specifics referenced
    !> from outside their module are made PUBLIC there (pub_keys,
    !> "module:specific") and added to the ONLY lists of USE statements of
    !> the module (only_use, the N_USE node, only_name).
    logical :: use_specifics = .false.
    logical, allocatable :: spec_ok(:), replaced(:)
    type(str_t), allocatable :: replaced_keys(:), pub_keys(:), only_name(:)
    integer, allocatable :: only_use(:)
    !> The module being written (for its PUBLIC and PRIVATE lists), or 0.
    integer :: access_mod = 0
    !> (--complex-as-real) While a CALL converting its arguments is written:
    !> names of converted arrays as written, not converted in place.
    logical :: zarg_plain = .false.
    ! - An instance of a parameterized derived type (insts, from the typing
    !   pass) becomes a derived type of its own, written where its type is
    !   defined, with the parameters' values in place of their names
    !   (sub_names, sub_vals while it is written); declarations name it, and
    !   x%n is the value.
    type(str_t), allocatable :: sub_names(:)
    integer(i8), allocatable :: sub_vals(:)
    integer :: nsub = 0
    !>   Only when every unit is translated (lower_pdts): a unit copied as
    !>   written uses the parameterized type itself, which is then written as
    !>   it was (its definition, and TYPE(t(...)) in declarations).
    logical :: lower_pdts = .false.
    !> - A conditional expression (F2023) in an assignment, CALL or PRINT is
    !>   computed before its statement, by an IF construct, into a temporary,
    !>   sfort_cond<k> (hoist_no, by node; ALLOCATABLE for arrays, which
    !>   gfortran 17 does not have, and CHARACTER), declared where the
    !>   executable part starts; the whole right side of an assignment is
    !>   instead an IF construct assigning the variable in each branch
    !>   (hoist_no -1). Elsewhere (a condition, an initializer) it
    !>   is written as it is. A CALL with a conditional argument whose
    !>   alternatives are variables or .NIL. becomes an IF construct with a
    !>   call for each alternative, as sfort compiles it.
    integer, allocatable :: hoist_no(:)
    integer :: nhoist = 0
    !> An actual argument of a CALL that cannot be changed (a constant, an
    !> expression, an active DO variable) given to a dummy the backend makes
    !> INTENT(INOUT) (copyable_dummy): its temporary, sfort_copy<k>, by node,
    !> declared with the hoists and assigned just before the CALL.
    integer, allocatable :: copy_no(:)
    !> An array item of a PRINT or WRITE with AT edits (ann%at_lower): its
    !> temporary, sfort_items<k> (packed to rank 1), indexed by sfort_k; -1
    !> for a variable of rank 1, indexed itself.
    integer, allocatable :: at_no(:)

contains

    !> The program root (as parsed, then typed by type_file) as Fortran
    !> source; src is the program's text, whose lines copied units come from.
    subroutine emit_fortran(root, src, srcname, text, summary)
        integer, value :: root
        character(*), intent(in) :: src, srcname
        character(:), allocatable, intent(out) :: text, summary
        integer :: i, u, j, pm_at, iface_at, p0
        integer, allocatable :: waiting(:)
        src_text = src
        iface_root = root
        if (allocated(cb_intents)) deallocate (cb_intents)
        if (allocated(cb_shapes)) deallocate (cb_shapes)
        call index_lines()
        out = ''
        written = repeat(' ', 4096)
        nwritten = 0
        omit_count = 0
        kinds_used = .false.
        gm_name = [str_t ::]
        gm_all = [str_t ::]
        report = ''
        depth = 0
        call put_comment('! Fortran generated by sfort from '//srcname//'.')
        call put_comment('! Units marked "copied" are the source text as written.')
        nval = 0
        if (allocated(val_decl)) deallocate (val_decl, val_ent, val_active)
        allocate (val_decl(16), val_ent(16), val_active(16))
        call find_enums(root)
        lower_pdts = all_translated(root)
        whole_program = .false.
        do i = 1, nkids(root)
            if (nodes(kid(root, i))%kind == N_PROGRAM) whole_program = .true.
        end do
        if (allocated(hoist_no)) deallocate (hoist_no)
        allocate (hoist_no(size(nodes)))
        hoist_no = 0
        nhoist = 0
        if (allocated(copy_no)) deallocate (copy_no)
        allocate (copy_no(size(nodes)))
        copy_no = 0
        if (allocated(at_no)) deallocate (at_no)
        allocate (at_no(size(nodes)))
        at_no = 0
        if (allocated(up)) deallocate (up, pos, goto_as, goto_loop)
        allocate (up(size(nodes)), pos(size(nodes)), goto_as(size(nodes)), goto_loop(size(nodes)))
        up = 0
        pos = 0
        goto_as = GOTO_KEPT
        goto_loop = 0
        call modules_before_program(root)
        call link_kids(root)
        fresh_start = root
        do i = 1, size(up)
            if (up(i) /= 0) then
                fresh_start = min(root, i)
                exit
            end if
        end do
        if (newunit_level > 0) call plan_newunits(root)
        call find_used_labels()
        call move_blocks()
        call copy_tails()
        if (.not. keep_goto) call loop_jumps()
        do i = 1, nenum
            call put_blank()
            call emit_enum_module(i)
        end do
        if (helper_calls(root)) then
            call put_blank()
            call emit_helper_module()
        end if
        pending_subs = [integer ::]
        cmt_last = 0
        trail_line = 0
        call prune_units(root)
        if (.not. keep_unused) call prune_locals(root)
        call plan_commons(root)
        call emit_common_modules()
        call plan_proc_module(root, srcname)
        call plan_proc_ifaces(root)
        call plan_lib_callbacks()
        call plan_error_stop(root)
        call plan_pure(root)
        call plan_elemental(root)
        call plan_simple(root)
        ! (The module of external procedures: after the modules it may use,
        ! before the units using it, which wait for it if they come first.)
        pm_at = nkids(root) + 1
        if (len(pmod) > 0) then
            pm_at = 1
            do i = 1, nkids(root)
                if (nodes(kid(root, i))%kind == N_MODULE) pm_at = i + 1
            end do
            do i = 1, nkids(root)
                if (in_pmod(kid(root, i)) .or. pm_user(kid(root, i))) then
                    pm_at = max(pm_at, i)
                    exit
                end if
            end do
        end if
        allocate (waiting(0))
        if (len(pmod) > 0 .and. use_interfaces) then
            ! (The procedures in place, each USEing the module for those it
            ! calls; the module, made from them, put in at pm_at.)
            iface_at = -1
            allocate (iface_text(0))
            do i = 1, nkids(root)
                u = kid(root, i)
                call flush_out()
                nmv_stack = 0
                if (i == pm_at) iface_at = nwritten + len(out)
                if (in_pmod(u)) then
                    p0 = nwritten + len(out)
                    call emit_unit(u)
                    call flush_out()
                    member_text(u)%s = text_range(p0, nwritten + len(out))
                    call add_interface(u, member_text(u)%s)
                else
                    call emit_unit(u)
                end if
            end do
            do i = 1, size(pending_subs)
                call put_blank()
                call copy_unit(pending_subs(i), 'submodule '//nodes(pending_subs(i))%name)
            end do
            call flush_out()
            if (iface_at < 0) iface_at = nwritten + len(out)
            block
                character(:), allocatable :: m
                integer :: q
                call note_gen_module(pmod, root, .true.)
                m = achar(10)//'module '//pmod//achar(10)//abstract_block()//'    interface'//achar(10)
                do q = 1, size(iface_text)
                    if (q > 1) m = m//achar(10)
                    m = m//iface_text(q)%s
                end do
                m = m//'    end interface'//achar(10)//'end module '//pmod//achar(10)
                text = written(1:nwritten)//out
                text = text(1:iface_at)//m//text(iface_at + 1:)
                text = with_copy_note(with_access(with_constants(with_module_constants(with_kinds( &
                    with_omitted(text))))))
            end block
            report = report//'module     '//pmod//': interfaces of the external procedures'//achar(10)
            summary = report
            return
        end if
        do i = 1, nkids(root)
            u = kid(root, i)
            call flush_out()
            nmv_stack = 0
            if (len(pmod) > 0) then
                if (i == pm_at) call module_then_waiting()
                if (in_pmod(u)) cycle
                if (i < pm_at .and. pm_user(u)) then
                    waiting = [waiting, i]
                    cycle
                end if
                call comments_from(i)
            end if
            call emit_unit(u)
        end do
        if (len(pmod) > 0 .and. pm_at > nkids(root)) call module_then_waiting()
        do i = 1, size(pending_subs)
            call put_blank()
            call copy_unit(pending_subs(i), 'submodule '//nodes(pending_subs(i))%name)
        end do
        text = written(1:nwritten)//out
        if (absi_at >= 0 .and. size(aifaces) > 0) text = text(1:absi_at)//abstract_block()//text(absi_at + 1:)
        text = with_access(with_constants(with_module_constants(with_kinds(with_omitted(text)))))
        if (allocated(partial_head)) text = with_partial(text)
        text = with_copy_note(text)
        if (shape_wrappers .and. len(pmod) > 0) text = text//wrapper_module(root, text)
        summary = report
    contains
        !> Modules that come after the main program in the file: moved before
        !> it, as gfortran compiles units in turn and the program may use
        !> them (sfort takes units in any order).
        subroutine modules_before_program(r)
            integer, value :: r
            integer :: q, at, m, w
            at = 0
            do q = 1, nkids(r)
                if (nodes(kid(r, q))%kind == N_PROGRAM) at = q
            end do
            if (at == 0) return
            do q = at + 1, nkids(r)
                if (nodes(kid(r, q))%kind /= N_MODULE) cycle
                m = kid(r, q)
                do w = q, at + 1, -1
                    call set_kid(r, w, kid(r, w - 1))
                end do
                call set_kid(r, at, m)
                at = at + 1
            end do
        end subroutine modules_before_program

        !> The text written from position a + 1 to b (written, then out).
        function text_range(a, b) result(t)
            integer, value :: a, b
            character(:), allocatable :: t
            if (b <= nwritten) then
                t = written(a + 1:b)
            else if (a >= nwritten) then
                t = out(a - nwritten + 1:b - nwritten)
            else
                t = written(a + 1:nwritten)//out(1:b - nwritten)
            end if
        end function text_range

        !> The module of external procedures, then the units waiting for it.
        subroutine module_then_waiting()
            call emit_proc_module(root)
            do j = 1, size(waiting)
                call flush_out()
                nmv_stack = 0
                call comments_from(waiting(j))
                call emit_unit(kid(root, waiting(j)))
            end do
            call flush_out()
            nmv_stack = 0
        end subroutine module_then_waiting

        !> Unit number q of the file, written out of order: its comments are
        !> those after the unit before it.
        subroutine comments_from(q)
            integer, value :: q
            cmt_last = 0
            if (q > 1) cmt_last = nodes(kid(root, q - 1))%end_line
            trail_line = cmt_last
        end subroutine comments_from

        !> Unit u of the file, written (or copied, or omitted).
        subroutine emit_unit(u)
            integer, value :: u
            if (lib_unit(u) > 0) then
                ! (A module given by another run has it; its comments too.)
                cmt_last = max(cmt_last, nodes(u)%end_line)
                return
            end if
            if (pruned(u)) then
                ! (Its comments go with it.)
                cmt_last = max(cmt_last, nodes(u)%end_line)
                call note_omitted(nodes(u)%name)
                return
            end if
            call put_blank()
            select case (nodes(u)%kind)
            case (N_MODULE)
                if (allocated(external_modules)) then
                    if (any(external_modules == nodes(u)%name)) return
                end if
                if (unit_ok(u)) then
                    call emit_module(u)
                else
                    call copy_unit(u, 'module '//nodes(u)%name)
                end if
            case (N_FUNCTION)
                if (is_block_data(u)) then
                    call emit_block_data(u)
                else if (unit_ok(u)) then
                    call emit_procedure(u)
                    call note_unit(u, 'procedure '//nodes(u)%name)
                else
                    call copy_unit(u, 'procedure '//nodes(u)%name)
                end if
            case (N_PROGRAM)
                if (unit_ok(u)) then
                    call emit_program(u)
                    call note_unit(u, 'program '//nodes(u)%name)
                else
                    call copy_unit(u, 'program '//nodes(u)%name)
                end if
            end select
        end subroutine emit_unit
    end subroutine emit_fortran

    !> The module of the file's external procedures (plan_proc_module): each
    !> written as a module procedure, with the comments before it.
    subroutine emit_proc_module(root)
        integer, value :: root
        integer :: i, u, p0
        call put_blank()
        call put('module '//pmod)
        call note_gen_module(pmod, root, keep_unused)
        ! (Its procedures' IMPLICIT NONE, once: pm_member.)
        depth = depth + 1
        call put(inone(0))
        depth = depth - 1
        call flush_out()
        absi_at = nwritten + len(out)
        call put('contains')
        depth = depth + 1
        do i = 1, nkids(root)
            u = kid(root, i)
            if (.not. in_pmod(u)) cycle
            call flush_out()
            nmv_stack = 0
            cmt_last = 0
            if (i > 1) cmt_last = nodes(kid(root, i - 1))%end_line
            trail_line = cmt_last
            call put_blank()
            call flush_out()
            p0 = nwritten + len(out)
            pm_member = u
            call emit_procedure(u)
            pm_member = 0
            call flush_out()
            if (p0 >= nwritten) then
                member_text(u)%s = out(p0 - nwritten + 1:)
            else
                member_text(u)%s = written(p0 + 1:nwritten)//out
            end if
            call note_unit(u, 'procedure '//nodes(u)%name)
        end do
        depth = depth - 1
        call put('end module '//pmod)
        report = report//'module     '//pmod//': the external procedures'//achar(10)
    end subroutine emit_proc_module

    !> The module of the file's external procedures (pmod; '' for none, as
    !> with --keep-external): each translated external procedure, but those
    !> a call reaches with arguments valid only without an explicit
    !> interface (external_why), those a module or a unit copied as written
    !> refers to (a module comes before the procedures that use it, and
    !> copied text keeps its EXTERNAL declarations), and those given an
    !> interface body. In a module every call of them has an explicit
    !> interface, which old code calls without. The module is named after
    !> the first file (srcname), with _procs, or --module-name.
    subroutine plan_proc_module(root, srcname)
        integer, value :: root
        character(*), intent(in) :: srcname
        integer :: i, u, n, cnt
        character(:), allocatable :: why
        logical, allocatable :: seen(:)
        pmod = ''
        if (allocated(in_pmod)) deallocate (in_pmod)
        allocate (in_pmod(size(nodes)))
        in_pmod = .false.
        allocate (pm_unit(0), pm_need(0))
        cnt = 0
        call plan_libraries()
        if (keep_external) return
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind /= N_FUNCTION) cycle
            if (index(nodes(u)%name, ' ') > 0 .or. is_block_data(u) .or. pruned(u) .or. .not. unit_ok(u)) cycle
            if (pm_find(nodes(u)%name) > 0) cycle
            in_pmod(u) = .true.
            cnt = cnt + 1
            call pm_add(u, cnt)
        end do
        if (.not. any(in_pmod)) return
        ! (Those that cannot go in it, for the reasons above.)
        do i = 1, nkids(root)
            u = kid(root, i)
            if (.not. in_pmod(u)) cycle
            why = external_why(u)
            if (len(why) > 0) call pm_out(u, why)
        end do
        allocate (seen(size(nodes)))
        seen = .false.
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_MODULE) then
                call refs_out(u, 'a module, '//nodes(u)%name//', refers to it')
            else if (.not. unit_ok(u) .and. (nodes(u)%kind == N_FUNCTION .or. nodes(u)%kind == N_PROGRAM)) then
                call refs_out(u, 'a unit copied as written, '//nodes(u)%name//', refers to it')
            else if (lib_unit(u) > 0) then
                ! (A procedure of the program that a library calls by name, as
                ! asa113 calls CRSWAP: the library's module has it EXTERNAL.)
                call refs_out(u, 'a library procedure, '//nodes(u)%name//', calls it')
            end if
        end do
        do i = 1, size(pending_subs)
            call refs_out(pending_subs(i), 'a submodule copied as written refers to it')
        end do
        seen = .false.
        do i = 1, nkids(root)
            call bodies_out(kid(root, i))
        end do
        if (use_interfaces) then
            ! (An interface body declares the dummies as the procedure does:
            ! not where their bounds, lengths or kinds use its variables.)
            do i = 1, nkids(root)
                u = kid(root, i)
                if (.not. in_pmod(u)) cycle
                why = locals_in_dummies(u)
                if (len(why) > 0) call pm_out(u, 'the declaration of a dummy uses its variable '//why)
            end do
        end if
        if (.not. any(in_pmod)) return
        ! (What the other units refer to, and the members as intrinsics.)
        seen = .false.
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_MODULE .or. pruned(u) .or. .not. unit_ok(u)) cycle
            if (nodes(u)%kind /= N_FUNCTION .and. nodes(u)%kind /= N_PROGRAM) cycle
            if (is_block_data(u)) cycle
            pm_unit = [pm_unit, u]
            pm_need = [pm_need, str_t('|')]
            call needs(u, u, u)
        end do
        ! The name.
        if (allocated(module_name_opt)) then
            pmod = module_name_opt
        else
            n = max(index(srcname, '/', back=.true.), index(srcname, achar(92), back=.true.))
            pmod = srcname(n + 1:)
            n = index(pmod, '.', back=.true.)
            if (n > 1) pmod = pmod(1:n - 1)
            do n = 1, len(pmod)
                if (pmod(n:n) >= 'A' .and. pmod(n:n) <= 'Z') then
                    pmod(n:n) = achar(iachar(pmod(n:n)) + 32)
                else if (.not. (pmod(n:n) >= 'a' .and. pmod(n:n) <= 'z') .and. &
                         .not. (pmod(n:n) >= '0' .and. pmod(n:n) <= '9')) then
                    pmod(n:n) = '_'
                end if
            end do
            if (len(pmod) == 0) pmod = 'f'
            if (pmod(1:1) < 'a' .or. pmod(1:1) > 'z') pmod = 'f_'//pmod
            if (len(pmod) > 57) pmod = pmod(1:57)
            pmod = pmod//trim(merge('_interfaces', '_procs     ', use_interfaces))
            do while (any([(nodes(kid(root, i))%name == pmod, i=1, nkids(root))]))
                pmod = pmod//'_'
            end do
        end if
    contains
        !> The units of the library files (lib_of), candidates of the hash
        !> table so that pm_find finds them, and what each other unit of the
        !> file refers to of them (lib_need).
        subroutine plan_libraries()
            integer :: k
            if (allocated(lib_of)) deallocate (lib_of)
            if (allocated(lib_need)) deallocate (lib_need)
            allocate (lib_of(size(nodes)))
            lib_of = 0
            if (.not. allocated(lib_modules)) return
            if (size(lib_modules) == 0) return
            do i = 1, nkids(root)
                u = kid(root, i)
                do k = 1, size(lib_modules)
                    if (nodes(u)%line >= lib_modules(k)%first .and. nodes(u)%line <= lib_modules(k)%last) lib_of(u) = k
                end do
                if (lib_of(u) == 0 .or. nodes(u)%kind /= N_FUNCTION) cycle
                if (index(nodes(u)%name, ' ') > 0 .or. is_block_data(u)) cycle
                if (pm_find(nodes(u)%name) > 0) cycle
                cnt = cnt + 1
                call pm_add(u, cnt)
            end do
            allocate (lib_need(size(nodes), size(lib_modules)))
            do i = 1, nkids(root)
                u = kid(root, i)
                if (lib_of(u) > 0) cycle
                if (nodes(u)%kind /= N_FUNCTION .and. nodes(u)%kind /= N_PROGRAM) cycle
                call lib_refs(u, u, u)
            end do
            ! (By line, for the procedures of a library's modules too.)
            call set_library_units([(library_lines(u), u=1, size(nodes))])
        end subroutine plan_libraries

        !> The library procedures the tree of n (in unit top, and the
        !> innermost unit in) refers to, for top's USE of them.
        recursive subroutine lib_refs(n, top, in)
            integer, value :: n, top, in
            integer :: q, f, k
            if (n <= 0 .or. n > size(nodes)) return
            if (n /= top .and. (nodes(n)%kind == N_FUNCTION .or. nodes(n)%kind == N_PROGRAM)) in = n
            if (allocated(nodes(n)%name) .and. (nodes(n)%kind == N_CALL .or. nodes(n)%kind == N_CALL_STMT .or. &
                                                nodes(n)%kind == N_NAME)) then
                f = pm_find(nodes(n)%name)
                if (f > 0) then
                    k = lib_of(f)
                    if (k > 0 .and. nodes(n)%name /= nodes(in)%name) then
                        if (names_procedure(in, nodes(n)%name)) then
                            if (.not. allocated(lib_need(top, k)%s)) lib_need(top, k)%s = '|'
                            if (index(lib_need(top, k)%s, '|'//nodes(n)%name//'|') == 0) &
                                lib_need(top, k)%s = lib_need(top, k)%s//nodes(n)%name//'|'
                        end if
                    end if
                end if
            end if
            call lib_refs(nodes(n)%a, top, in)
            call lib_refs(nodes(n)%b, top, in)
            call lib_refs(nodes(n)%d, top, in)
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) call lib_refs(nodes(n)%c, top, in)
            do q = 1, nkids(n)
                call lib_refs(kid(n, q), top, in)
            end do
        end subroutine lib_refs

        !> Procedure u left out of the module, and why.
        subroutine pm_out(u, why)
            integer, value :: u
            character(*), intent(in) :: why
            if (.not. in_pmod(u)) return
            in_pmod(u) = .false.
            report = report//'external   '//nodes(u)%name//': '//why//achar(10)
        end subroutine pm_out

        !> The procedures named in the tree of n left out of the module.
        recursive subroutine refs_out(n, why)
            integer, value :: n
            character(*), intent(in) :: why
            integer :: q, f
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            if (allocated(nodes(n)%name)) then
                f = pm_find(nodes(n)%name)
                if (f > 0) call pm_out(f, why)
            end if
            call refs_out(nodes(n)%a, why)
            call refs_out(nodes(n)%b, why)
            call refs_out(nodes(n)%d, why)
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) call refs_out(nodes(n)%c, why)
            do q = 1, nkids(n)
                call refs_out(kid(n, q), why)
            end do
        end subroutine refs_out

        !> The procedures given an interface body in the tree of n left out.
        recursive subroutine bodies_out(n)
            integer, value :: n
            integer :: q, f
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            if (nodes(n)%kind == N_INTERFACE) then
                do q = 1, nkids(n)
                    if (nodes(kid(n, q))%kind /= N_FUNCTION) cycle
                    f = pm_find(nodes(kid(n, q))%name)
                    if (f > 0) call pm_out(f, 'it has an interface body')
                end do
                return
            end if
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_PROGRAM .and. nodes(n)%kind /= N_MODULE &
                .and. nodes(n)%kind /= N_CONTAINS) return
            do q = 1, nkids(n)
                call bodies_out(kid(n, q))
            end do
        end subroutine bodies_out

        !> The procedures of the module the tree of n (in unit top, and the
        !> innermost unit in) refers to: by a unit outside the module, as
        !> procedures it needs; by one in it, as intrinsics of their names.
        recursive subroutine needs(n, top, in)
            integer, value :: n, top, in
            integer :: q, f, k
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            if (n /= top .and. (nodes(n)%kind == N_FUNCTION .or. nodes(n)%kind == N_PROGRAM)) in = n
            k = size(pm_unit)
            if (allocated(nodes(n)%name) .and. (nodes(n)%kind == N_CALL .or. nodes(n)%kind == N_CALL_STMT .or. &
                                                nodes(n)%kind == N_NAME)) then
                f = pm_find(nodes(n)%name)
                if (f > 0) then
                    if (.not. in_pmod(f) .or. nodes(n)%name == nodes(in)%name) then
                        continue
                    else if (in_pmod(top) .and. .not. use_interfaces) then
                        if (nodes(n)%kind == N_CALL .and. n <= size(ann)) then
                            if (ann(n)%callee == CALLEE_INTRINSIC .and. &
                                index(pm_need(k)%s, '|'//nodes(n)%name//'|') == 0) &
                                pm_need(k)%s = pm_need(k)%s//nodes(n)%name//'|'
                        end if
                    else if (names_procedure(in, nodes(n)%name)) then
                        if (index(pm_need(k)%s, '|'//nodes(n)%name//'|') == 0) &
                            pm_need(k)%s = pm_need(k)%s//nodes(n)%name//'|'
                    end if
                end if
            end if
            call needs(nodes(n)%a, top, in)
            call needs(nodes(n)%b, top, in)
            call needs(nodes(n)%d, top, in)
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) call needs(nodes(n)%c, top, in)
            do q = 1, nkids(n)
                call needs(kid(n, q), top, in)
            end do
        end subroutine needs

        !> A variable of procedure u (not a dummy or named constant) that the
        !> declaration of a dummy or the result uses (in a bound, length or
        !> kind), or ''.
        function locals_in_dummies(u) result(nm)
            integer, value :: u
            character(:), allocatable :: nm
            integer :: q, e, st, args, k
            logical :: dum
            nm = ''
            args = nodes(u)%a
            do q = 1, nkids(u)
                st = kid(u, q)
                if (nodes(st)%kind /= N_DECL) cycle
                do e = 1, nkids(st)
                    dum = nodes(kid(st, e))%name == nodes(u)%name
                    if (nodes(u)%b /= 0) dum = dum .or. nodes(kid(st, e))%name == nodes(nodes(u)%b)%name
                    if (args > 0) then
                        do k = 1, nkids(args)
                            if (nodes(kid(args, k))%name == nodes(kid(st, e))%name) dum = .true.
                        end do
                    end if
                    if (.not. dum) cycle
                    call local_names(nodes(kid(st, e))%b, u, nm)
                    call local_names(nodes(st)%a, u, nm)
                    call local_names(nodes(st)%b, u, nm)
                    call local_names(nodes(st)%c, u, nm)
                    if (len(nm) > 0) return
                end do
            end do
        end function locals_in_dummies

        recursive subroutine local_names(n, u, nm)
            integer, value :: n, u
            character(:), allocatable, intent(inout) :: nm
            integer :: q
            if (n <= 0 .or. len(nm) > 0) return
            if (allocated(nodes(n)%name) .and. (nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL)) then
                if (local_variable(u, nodes(n)%name)) then
                    nm = nodes(n)%name
                    return
                end if
            end if
            call local_names(nodes(n)%a, u, nm)
            call local_names(nodes(n)%b, u, nm)
            call local_names(nodes(n)%c, u, nm)
            call local_names(nodes(n)%d, u, nm)
            do q = 1, nkids(n)
                call local_names(kid(n, q), u, nm)
            end do
        end subroutine local_names
    end subroutine plan_proc_module

    !> The abstract interfaces of dummy procedures (proc_iface_level): which
    !> procedures of the file reach each dummy procedure of a procedure of
    !> the module, directly or through dummies of other procedures passing
    !> theirs on (what the typing pass recorded, pe_*). A dummy that only
    !> procedures with the same characteristics (iface_key) reach gets an
    !> interface made from them, shared by all dummies with those; one that
    !> anything else may reach (an intrinsic, a procedure kept external, the
    !> callers of a procedure the file never calls) keeps EXTERNAL, but at
    !> level 2 one no call of the file reaches gets one assumed from how it
    !> is called (assumed_iface).
    subroutine plan_proc_ifaces(root)
        integer, value :: root
        integer, allocatable :: dp(:), dj(:), lk_to(:), lk_from(:)
        type :: ints_t
            integer, allocatable :: v(:)
        end type ints_t
        type(ints_t), allocatable :: src(:)
        logical, allocatable :: open(:), hasent(:)
        type(str_t), allocatable :: keys(:), texts(:)
        integer :: i, u, k, nd, e, d, f, q, m
        logical :: grew
        character(:), allocatable :: key, key1, text
        allocate (pdums(0), aifaces(0), member_text(size(nodes)))
        if (proc_iface_level == 0 .or. .not. allocated(pmod)) return
        if (len(pmod) == 0) return
        ! The dummy procedures of the module's procedures.
        allocate (dp(0), dj(0))
        do i = 1, nkids(root)
            u = kid(root, i)
            if (.not. in_pmod(u) .or. nodes(u)%a <= 0) cycle
            do k = 1, nkids(nodes(u)%a)
                if (dummy_procedure(u, nodes(kid(nodes(u)%a, k))%name)) then
                    dp = [dp, u]
                    dj = [dj, k]
                end if
            end do
        end do
        nd = size(dp)
        if (nd == 0) return
        allocate (src(nd), open(nd), hasent(nd), lk_to(0), lk_from(0))
        open = .false.
        hasent = .false.
        do d = 1, nd
            allocate (src(d)%v(0))
        end do
        ! What the calls pass them.
        do e = 1, npe
            d = dum_at(pe_p(e), pe_j(e))
            if (d == 0) cycle
            hasent(d) = .true.
            select case (pe_kind(e))
            case (1)
                if (len(iface_key(pe_q(e))) > 0) then
                    if (.not. any(src(d)%v == pe_q(e))) src(d)%v = [src(d)%v, pe_q(e)]
                else
                    open(d) = .true.
                end if
            case (2)
                f = dum_at(pe_q(e), pe_qj(e))
                if (f == 0) then
                    open(d) = .true.
                else if (f /= d) then
                    lk_to = [lk_to, d]
                    lk_from = [lk_from, f]
                end if
            case default
                open(d) = .true.
            end select
        end do
        ! (A dummy no call reaches may be given anything, by the callers
        ! from outside.)
        do d = 1, nd
            if (.not. hasent(d)) open(d) = .true.
        end do
        grew = .true.
        do while (grew)
            grew = .false.
            do m = 1, size(lk_to)
                d = lk_to(m)
                f = lk_from(m)
                if (open(f) .and. .not. open(d)) then
                    open(d) = .true.
                    grew = .true.
                end if
                do q = 1, size(src(f)%v)
                    if (any(src(d)%v == src(f)%v(q))) cycle
                    src(d)%v = [src(d)%v, src(f)%v(q)]
                    grew = .true.
                end do
            end do
        end do
        ! (Those whose sources agree and whose calls fit them; not those
        ! another without passes its dummy to.)
        allocate (keys(nd), texts(nd))
        do d = 1, nd
            key = ''
            text = ''
            if (.not. open(d) .and. size(src(d)%v) > 0) then
                key = iface_key(src(d)%v(1))
                do q = 2, size(src(d)%v)
                    key1 = iface_key(src(d)%v(q))
                    if (key1 /= key) key = ''
                end do
                if (len(key) > 0) then
                    if (.not. calls_fit(dp(d), dj(d), src(d)%v(1))) key = ''
                end if
            else if (proc_iface_level >= 2 .and. (.not. hasent(d) .or. only_links(d))) then
                ! (Also one reached only by dummies passed on, if theirs are
                ! the same: below.)
                call chain_assumed(dp(d), dj(d), key, text, 0)
            end if
            keys(d)%s = key
            texts(d)%s = text
        end do
        grew = .true.
        do while (grew)
            grew = .false.
            do m = 1, size(lk_to)
                if (len(keys(lk_to(m))%s) == 0) cycle
                if (keys(lk_from(m))%s /= keys(lk_to(m))%s .and. &
                    (len(texts(lk_to(m))%s) > 0 .or. len(keys(lk_from(m))%s) == 0)) then
                    keys(lk_to(m))%s = ''
                    grew = .true.
                end if
            end do
        end do
        do d = 1, nd
            key = keys(d)%s
            text = texts(d)%s
            if (len(key) == 0) cycle
            f = 0
            do q = 1, size(aifaces)
                if (aifaces(q)%key == key) f = q
            end do
            if (f == 0) then
                key1 = iface_name(key)
                aifaces = [aifaces, aiface_t(key1, key, text, src(d)%v, len(text) > 0 .and. proc_iface_level /= 3, &
                                             len(text) > 0)]
                f = size(aifaces)
            else if (.not. aifaces(f)%assumed) then
                do q = 1, size(src(d)%v)
                    if (.not. any(aifaces(f)%srcs == src(d)%v(q))) aifaces(f)%srcs = [aifaces(f)%srcs, src(d)%v(q)]
                end do
            end if
            pdums = [pdums, pdum_t(dp(d), dj(d), f)]
            if (use_interfaces) then
                do q = 1, size(pm_unit)
                    if (pm_unit(q) /= dp(d)) cycle
                    if (index(pm_need(q)%s, '|'//aifaces(f)%name//'|') == 0) &
                        pm_need(q)%s = pm_need(q)%s//aifaces(f)%name//'|'
                end do
            end if
        end do
    contains
        integer function dum_at(p, j) result(r)
            integer, value :: p, j
            do r = 1, nd
                if (dp(r) == p .and. dj(r) == j) return
            end do
            r = 0
        end function dum_at

        !> Whether every call reaching dummy d passes a dummy procedure of
        !> the caller (pe_kind 2) of the module's procedures.
        logical function only_links(d) result(yes)
            integer, value :: d
            integer :: e
            yes = .false.
            do e = 1, npe
                if (dum_at(pe_p(e), pe_j(e)) /= d) cycle
                if (pe_kind(e) /= 2) return
                if (dum_at(pe_q(e), pe_qj(e)) == 0) return
            end do
            yes = .true.
        end function only_links

        !> A name for the interface of key, unique: from the types, as
        !> dp_fn_dp_int for a DOUBLE PRECISION function of a DOUBLE PRECISION
        !> and an INTEGER, sub_... for a subroutine.
        function iface_name(key) result(nm)
            character(*), intent(in) :: key
            character(:), allocatable :: nm, base
            integer :: c, n
            base = key(index(key, '=') + 1:)
            if (len(base) > 40) then
                ! (sub_17args, real_fn_5args.)
                c = 0
                do n = 1, len(key)
                    if (key(n:n) == '|') c = c + 1
                end do
                base = base(1:index(base, '_') - 1)
                if (index(key(1:2), 'F') > 0) base = base//'_fn'
                base = base//'_'//int_str(int(c, kind=i8))//'args'
            end if
            nm = base
            n = 1
            do
                if (pm_find(nm) == 0 .and. .not. any([(aifaces(c)%name == nm, c=1, size(aifaces))])) exit
                n = n + 1
                nm = base//'_'//int_str(int(n, kind=i8))
            end do
        end function iface_name
    end subroutine plan_proc_ifaces

    !> The declarations of u's dummy procedures with abstract interfaces,
    !> procedure(name) :: f, at the end of its specification part (after
    !> its own IMPLICIT NONE and declarations).
    subroutine put_proc_dummies(u)
        integer, value :: u
        integer :: j
        if (.not. allocated(pdums)) return
        do j = 1, size(pdums)
            if (pdums(j)%p /= u) cycle
            call put('procedure('//aifaces(pdums(j)%iface)%name//') :: '// &
                     nodes(kid(nodes(u)%a, pdums(j)%j))%name)
        end do
    end subroutine put_proc_dummies

    !> Name, never referenced, left out: counted for the header, and listed
    !> by --verbose.
    subroutine note_omitted(name)
        character(*), intent(in) :: name
        omit_count = omit_count + 1
        report = report//'omitted    '//name//': never referenced'//achar(10)
    end subroutine note_omitted

    !> Text t with a line saying how much was left out (omit_count) after
    !> its header.
    function with_omitted(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        character(*), parameter :: hdr = '! Units marked "copied" are the source text as written.'//achar(10)
        integer :: p
        r = t
        if (omit_count == 0) return
        p = index(t, hdr)
        if (p == 0) return
        p = p + len(hdr) - 1
        r = t(1:p)//'! sfort: '//int_str(int(omit_count, kind=i8))//' never referenced, left out (--verbose lists'// &
            ' them, --keep-unused keeps them).'//achar(10)//t(p + 1:)
    end function with_omitted

    !> In a module being written whose specification part uses dp of
    !> sfort_kinds: a PRIVATE statement for it, so that the module's users
    !> do not get it (they USE sfort_kinds themselves).
    subroutine private_kinds()
        integer :: i, j
        character(:), allocatable :: nm
        if (mod_private) return
        i = index(use_need, '|sfort_kinds:')
        if (i == 0) return
        nm = use_need(i + 13:)
        j = index(nm, '|')
        nm = nm(1:j - 1)
        j = index(nm, ' =>')
        if (j > 0) nm = nm(1:j - 1)
        call put('private :: '//nm)
    end subroutine private_kinds

    !> Module m (translated, of the source) PRIVATE by default, with PUBLIC
    !> for each entity it declares or imports by USE ONLY that is not given
    !> an access already: the same as default PUBLIC. Not where a USE
    !> without ONLY could pass on names (they cannot be listed), nor with an
    !> enumeration, or a default access statement.
    subroutine put_access(m)
        integer, value :: m
        character(:), allocatable :: names, given, pre
        integer :: j, x, e, y
        if (.not. default_private) return
        pre = nodes(m)%name//':'
        given = '|'
        do j = 1, nkids(m)
            x = kid(m, j)
            select case (nodes(x)%kind)
            case (N_USE)
                if (nodes(x)%ival /= 1) return
            case (N_ENUM_TYPE)
                return
            case (N_ACCESS)
                if (nkids(x) == 0) return
                do e = 1, nkids(x)
                    given = given//nodes(kid(x, e))%name//'|'
                end do
            end select
        end do
        names = ''
        do j = 1, nkids(m)
            x = kid(m, j)
            select case (nodes(x)%kind)
            case (N_USE)
                do e = 1, nkids(x)
                    y = kid(x, e)
                    if (env_use_item(x, y)) cycle
                    call add(nodes(y)%name)
                end do
            case (N_DECL)
                if (iand(nodes(x)%ival, int(DECL_PRIVATE + DECL_PUBLIC, kind=i8)) /= 0) cycle
                do e = 1, nkids(x)
                    call add(nodes(kid(x, e))%name)
                end do
            case (N_TYPEDEF, N_INTERFACE)
                if (allocated(nodes(x)%name)) then
                    if (len(nodes(x)%name) > 0 .and. .not. pruned(x) .and. .not. replaced(x)) then
                        ! (A parameterized type written as its instances.)
                        if (nodes(x)%kind == N_TYPEDEF .and. lower_pdts .and. nodes(x)%b /= 0) then
                            do e = 1, ninst
                                if (insts(e)%node == x) call add(insts(e)%key)
                            end do
                        else
                            call add(nodes(x)%name)
                        end if
                    end if
                end if
            case (N_NAMELIST)
                do e = 1, nkids(x)
                    call add(nodes(kid(x, e))%name)
                end do
            case (N_FUNCTION)
                if (.not. pruned(x)) call add(nodes(x)%name)
            end select
        end do
        mod_private = .true.
        call put('private')
        call put_public(names)
    contains
        subroutine add(nm)
            character(*), intent(in) :: nm
            if (len(nm) == 0) return
            if (index(given, '|'//nm//'|') > 0) return
            if (has_key(pub_keys, pre//nm) .or. has_key(pruned_ents, pre//nm)) return
            if (index(','//names//',', ', '//nm//',') > 0 .or. index(names//',', nm//',') == 1) return
            if (len(names) > 0) names = names//', '
            names = names//nm
            given = given//nm//'|'
        end subroutine add
    end subroutine put_access

    !> PUBLIC statements for the names of list names ("a, b, ..."), each
    !> line within JOIN_WIDTH.
    subroutine put_public(names)
        character(*), intent(in) :: names
        character(:), allocatable :: line, rest, nm
        integer :: c
        rest = names
        line = ''
        do while (len(rest) > 0)
            c = index(rest, ', ')
            if (c == 0) then
                nm = rest
                rest = ''
            else
                nm = rest(1:c - 1)
                rest = rest(c + 2:)
            end if
            if (len(line) > 0 .and. 4*depth + len('public :: ') + len(line) + 2 + len(nm) > JOIN_WIDTH) then
                call put('public :: '//line)
                line = ''
            end if
            if (len(line) > 0) line = line//', '
            line = line//nm
        end do
        if (len(line) > 0) call put('public :: '//line)
    end subroutine put_public

    !> A module the backend makes, for with_access: its procedures (those
    !> of the module of procedures, root) public whatever uses them, if all.
    subroutine note_gen_module(name, root, all)
        character(*), intent(in) :: name
        integer, value :: root
        logical, intent(in) :: all
        character(:), allocatable :: procs
        integer :: i
        if (.not. allocated(gm_name)) then
            gm_name = [str_t ::]
            gm_all = [str_t ::]
        end if
        procs = '|'
        if (all .and. root > 0) then
            do i = 1, nkids(root)
                if (.not. in_pmod(kid(root, i))) cycle
                if (pruned(kid(root, i))) cycle
                procs = procs//nodes(kid(root, i))%name//'|'
            end do
        end if
        gm_name = [gm_name, str_t(name)]
        gm_all = [gm_all, str_t(procs)]
    end subroutine note_gen_module

    !> Text t with each module the backend made (gm_name) PRIVATE by
    !> default, after its IMPLICIT statement (or its first line), with
    !> PUBLIC for the names USE ONLY statements of it take, and those it
    !> must have all of (gm_all): its private :: dp then goes. Not a module
    !> some USE takes without ONLY.
    function with_access(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        type(str_t), allocatable :: lines(:)
        character(:), allocatable :: names, ln, list, nm, blk, mline
        integer :: g, i, p, q, c, ms, me, ins, k
        logical :: whole
        r = t
        if (.not. default_private .or. .not. allocated(gm_name)) return
        if (size(gm_name) == 0) return
        ! The USE statements, continuations joined.
        allocate (lines(0))
        p = 1
        ln = ''
        do while (p <= len(r))
            q = index(r(p:), achar(10))
            if (q == 0) q = len(r) - p + 2
            nm = trim(adjustl(r(p:p + q - 2)))
            p = p + q
            if (len(ln) > 0) then
                if (len(nm) > 0) then
                    if (nm(1:1) == '&') nm = nm(2:)
                end if
                ln = ln//nm
            else
                if (index(nm, 'use ') /= 1) cycle
                ln = nm
            end if
            if (ln(len(ln):len(ln)) == '&') then
                ln = ln(1:len(ln) - 1)
                cycle
            end if
            lines = [lines, str_t(ln)]
            ln = ''
        end do
        do g = 1, size(gm_name)
            names = ''
            whole = .false.
            do i = 1, size(lines)
                ln = lines(i)%s
                if (index(ln, 'use '//gm_name(g)%s) /= 1) cycle
                k = len('use '//gm_name(g)%s)
                if (len(ln) == k) then
                    whole = .true.
                    cycle
                end if
                if (ln(k + 1:k + 1) /= ',') cycle
                c = index(ln, 'only:')
                if (c == 0) then
                    whole = .true.
                    cycle
                end if
                list = ln(c + 5:)//','
                do while (len(list) > 0)
                    c = index(list, ',')
                    nm = trim(adjustl(list(1:c - 1)))
                    list = list(c + 1:)
                    if (index(nm, '=>') > 0) nm = trim(adjustl(nm(index(nm, '=>') + 2:)))
                    call add(nm)
                end do
            end do
            if (whole) cycle
            list = gm_all(g)%s(2:)
            do while (len(list) > 0)
                c = index(list, '|')
                call add(list(1:c - 1))
                list = list(c + 1:)
            end do
            ! Its place, and its first IMPLICIT line.
            mline = achar(10)//'module '//gm_name(g)%s//achar(10)
            ms = index(r, mline)
            if (ms == 0) cycle
            me = index(r(ms + 1:), achar(10)//'end module '//gm_name(g)%s//achar(10))
            if (me == 0) cycle
            me = ms + me
            ! (ins: the newline after which it goes.)
            ins = ms + len(mline) - 1
            k = index(r(ins:me), achar(10)//'    implicit ')
            if (k > 0) then
                if (index(r(ins:ins + k), 'contains') == 0) then
                    ins = ins + k
                    ins = ins + index(r(ins + 1:), achar(10))
                end if
            end if
            ! (Its private :: dp goes.)
            k = index(r(ms:me), achar(10)//'    private :: dp'//achar(10))
            if (k > 0) then
                k = ms + k - 1
                r = r(1:k)//r(k + len('    private :: dp') + 2:)
            end if
            blk = '    private'//achar(10)
            ln = ''
            list = names
            do while (len(list) > 0)
                c = index(list, ', ')
                if (c == 0) then
                    nm = list
                    list = ''
                else
                    nm = list(1:c - 1)
                    list = list(c + 2:)
                end if
                if (len(ln) > 0 .and. 14 + len(ln) + 2 + len(nm) > JOIN_WIDTH) then
                    blk = blk//'    public :: '//ln//achar(10)
                    ln = ''
                end if
                if (len(ln) > 0) ln = ln//', '
                ln = ln//nm
            end do
            if (len(ln) > 0) blk = blk//'    public :: '//ln//achar(10)
            r = r(1:ins)//blk//r(ins + 1:)
        end do
    contains
        subroutine add(x)
            character(*), intent(in) :: x
            if (len(x) == 0) return
            if (index(', '//names//',', ', '//x//',') > 0) return
            if (len(names) > 0) names = names//', '
            names = names//x
        end subroutine add
    end function with_access

    !> Text t with the named constants that several procedures and programs
    !> define alike (the same name, type, attributes and value, in a
    !> declaration of their own line) reported, and with share_constants
    !> defined once, in a module sfort_constants after sfort_kinds, which
    !> those units USE in place of their declarations. Only constants whose
    !> declarations name nothing but intrinsics and the dp of sfort_kinds;
    !> not in a unit with a USE without ONLY, whose names could clash.
    function with_constants(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        type(str_t), allocatable :: ln(:), keys(:), names(:), unames(:)
        integer, allocatable :: kline(:), kunit(:), stack(:), uat(:), ufrom(:)
        logical, allocatable :: udp(:), uopen(:), ukind_ok(:), drop(:), line_drop(:)
        character(:), allocatable :: tl, w, spec, ents, ent, nm, key, rest, mod, pubs, uses, lst, vals
        integer :: i, j, k, p, q, n, nu, top, lvl, c, a, best, cnt, ns, nr, nk
        integer, allocatable :: gid(:), nid(:), gcount(:), nextg(:), nextn(:), lastg(:), lastn(:), ncount(:)
        logical :: ok, needs_dp, any_shared
        r = t
        ! Its lines.
        n = 1
        do p = 1, len(t)
            if (t(p:p) == achar(10)) n = n + 1
        end do
        allocate (ln(n))
        p = 1
        n = 0
        do while (p <= len(t))
            q = index(t(p:), achar(10))
            if (q == 0) q = len(t) - p + 2
            n = n + 1
            ln(n)%s = t(p:p + q - 2)
            p = p + q
        end do
        allocate (keys(0), names(0), kline(0), kunit(0), unames(n), uat(n), ufrom(n), udp(n), uopen(n), &
                  ukind_ok(n), stack(n))
        nu = 0
        top = 0
        ns = 0
        ! The units (programs, procedures, modules) and the constants
        ! declared in programs and procedures.
        do i = 1, n
            tl = trim(adjustl(ln(i)%s))
            if (len(tl) == 0) cycle
            if (tl(1:1) == '!') cycle
            if (is_end(tl)) then
                if (ns > 0) ns = ns - 1
                cycle
            end if
            nm = unit_head(tl, k)
            if (len(nm) > 0) then
                nu = nu + 1
                unames(nu)%s = nm
                uat(nu) = i
                ufrom(nu) = i
                ! (dp of sfort_kinds, from the host too.)
                udp(nu) = .false.
                if (ns > 0) udp(nu) = udp(stack(ns))
                uopen(nu) = .true.
                ukind_ok(nu) = k /= 1
                ns = ns + 1
                stack(ns) = nu
                cycle
            end if
            if (ns == 0) cycle
            top = stack(ns)
            ! (A continuation line: of the USE, where the USEs end.)
            if (i > 1) then
                w = trim(ln(i - 1)%s)
                if (len(w) > 0) then
                    if (w(len(w):len(w)) == '&') then
                        if (uat(top) == i - 1) uat(top) = i
                        cycle
                    end if
                end if
            end if
            if (index(tl, 'use ') == 1 .or. index(tl, 'use,') == 1) then
                if (uopen(top)) uat(top) = i
                if (index(tl, 'use sfort_kinds,') == 1 .and. has_word(tl, 'dp')) udp(top) = .true.
                if (index(tl, ', only:') == 0) ukind_ok(top) = .false.
                cycle
            end if
            uopen(top) = .false.
            if (.not. ukind_ok(top)) cycle
            ! (A declaration of named constants, on one line.)
            p = index(tl, ' :: ')
            if (p == 0 .or. index(tl, '!') > 0 .or. tl(len(tl):len(tl)) == '&') cycle
            if (i > 1) then
                if (len_trim(ln(i - 1)%s) > 0) then
                    w = trim(ln(i - 1)%s)
                    if (w(len(w):len(w)) == '&') cycle
                end if
            end if
            spec = tl(1:p - 1)
            if (index(spec, ', parameter') == 0 .or. .not. is_decl_spec(spec)) cycle
            ents = tl(p + 4:)
            a = 1
            lvl = 0
            do j = 1, len(ents) + 1
                if (j <= len(ents)) then
                    select case (ents(j:j))
                    case ('(', '[')
                        lvl = lvl + 1
                        cycle
                    case (')', ']')
                        lvl = lvl - 1
                        cycle
                    case ('''', '"')
                        lvl = lvl + 100
                        cycle
                    case (',')
                        if (lvl /= 0) cycle
                    case default
                        cycle
                    end select
                end if
                ent = trim(adjustl(ents(a:j - 1)))
                a = j + 1
                nm = decl_names(ent)
                if (len(nm) < 2) cycle
                nm = nm(1:len(nm) - 1)
                if (nm == 'dp' .or. nm == 'sfort_dp') cycle
                if (index(ent, '=') == 0) cycle
                ! (Nothing named but intrinsics and dp; dp of sfort_kinds.)
                ok = .true.
                needs_dp = .false.
                rest = spec//' '//ent(len(nm) + 1:)
                call words_ok(rest, ok, needs_dp)
                if (.not. ok) cycle
                if (needs_dp .and. .not. udp(top)) cycle
                keys = [keys, str_t(spec//' :: '//ent)]
                names = [names, str_t(nm)]
                kline = [kline, i]
                kunit = [kunit, top]
            end do
        end do
        if (size(keys) == 0) return
        ! Which to share: for each name, the definition most units have,
        ! if two or more do. (gid: the first with the same declaration;
        ! nid: with the same name.)
        nk = size(keys)
        allocate (drop(nk), gid(nk), nid(nk), gcount(nk))
        call first_alike(keys, gid)
        call first_alike(names, nid)
        ! (Each group's members chained: nextg by declaration, nextn by
        ! name; ncount, the definitions of a name.)
        allocate (nextg(nk), nextn(nk), lastg(nk), lastn(nk), ncount(nk))
        gcount = 0
        ncount = 0
        nextg = 0
        nextn = 0
        lastg = 0
        lastn = 0
        do k = 1, nk
            gcount(gid(k)) = gcount(gid(k)) + 1
            ncount(nid(k)) = ncount(nid(k)) + 1
            if (lastg(gid(k)) > 0) nextg(lastg(gid(k))) = k
            lastg(gid(k)) = k
            if (lastn(nid(k)) > 0) nextn(lastn(nid(k))) = k
            lastn(nid(k)) = k
        end do
        drop = .false.
        mod = ''
        pubs = ''
        needs_dp = .false.
        any_shared = .false.
        do i = 1, nk
            if (nid(i) /= i) cycle
            cnt = ncount(i)
            if (cnt < 2) cycle
            best = 0
            vals = ''
            j = i
            do while (j > 0)
                if (gid(j) /= j) then
                    j = nextn(j)
                    cycle
                end if
                lst = ''
                k = j
                do while (k > 0)
                    if (len(lst) > 0) lst = lst//', '
                    lst = lst//unames(kunit(k))%s
                    k = nextg(k)
                end do
                vals = vals//'; '//keys(j)%s(index(keys(j)%s, ' :: ') + 4:)//' in '//lst
                if (best == 0) then
                    best = j
                else if (gcount(j) > gcount(best)) then
                    best = j
                end if
                j = nextn(j)
            end do
            report = report//'constant   '//names(i)%s//': '//int_str(int(cnt, kind=i8))//' definitions'//vals// &
                     achar(10)
            if (.not. share_constants .or. gcount(best) < 2) cycle
            any_shared = .true.
            if (len(pubs) > 0) pubs = pubs//', '
            pubs = pubs//names(i)%s
            mod = mod//'    '//keys(best)%s//achar(10)
            if (has_word(keys(best)%s, 'dp')) needs_dp = .true.
            k = best
            do while (k > 0)
                drop(k) = .true.
                k = nextg(k)
            end do
            report = report//'shared     '//names(i)%s//': in module sfort_constants'//achar(10)
        end do
        if (.not. any_shared) return
        ! The units' declarations without them, and their USEs.
        allocate (line_drop(n))
        line_drop = .false.
        do k = 1, nk
            if (drop(k)) line_drop(kline(k)) = .true.
        end do
        deallocate (r)
        allocate (character(len(t) + 64*nu + 64) :: r)
        nr = 0
        do i = 1, n
            tl = ln(i)%s
            if (line_drop(i)) then
                p = index(tl, ' :: ')
                w = kept_entities(tl(p + 4:), i)
                if (len(w) > 0) call add_text(tl(1:p + 3)//w//achar(10))
            else
                call add_text(tl//achar(10))
            end if
            do k = 1, nu
                if (uat(k) /= i) cycle
                uses = ''
                do j = 1, size(keys)
                    if (.not. drop(j) .or. kunit(j) /= k) cycle
                    if (index(', '//uses//',', ', '//names(j)%s//',') > 0) cycle
                    if (len(uses) > 0) uses = uses//', '
                    uses = uses//names(j)%s
                end do
                if (len(uses) == 0) cycle
                w = ln(uat(k))%s
                if (uat(k) == ufrom(k)) then
                    w = repeat(' ', len(w) - len_trim(adjustl(w)) + 4)
                else
                    w = repeat(' ', len(w) - len_trim(adjustl(w)))
                end if
                call add_text(w//'use sfort_constants, only: '//uses//achar(10))
            end do
        end do
        ! (Through a copy: r = r(1:nr) takes a temporary on the stack.)
        if (len(t) > 0) then
            if (t(len(t):len(t)) /= achar(10)) nr = nr - 1
        end if
        block
            character(:), allocatable :: cut
            allocate (character(nr) :: cut)
            cut(1:nr) = r(1:nr)
            call move_alloc(cut, r)
        end block
        ! The module, after sfort_kinds (or the header comments).
        w = 'module sfort_constants'//achar(10)// &
            '    ! Named constants several units define alike.'//achar(10)
        if (needs_dp) w = w//'    use sfort_kinds, only: dp'//achar(10)
        w = w//'    implicit none'//achar(10)//'    private'//achar(10)//'    public :: '//pubs//achar(10)// &
            mod//'end module sfort_constants'//achar(10)//achar(10)
        p = index(r, 'end module sfort_kinds'//achar(10))
        if (p > 0) then
            p = p + len('end module sfort_kinds') + 1
            if (p <= len(r)) then
                if (r(p:p) == achar(10)) p = p + 1
            end if
        else
            p = 1
            do while (p <= len(r))
                if (r(p:p) /= '!') exit
                q = index(r(p:), achar(10))
                if (q == 0) exit
                p = p + q
            end do
            if (p <= len(r)) then
                if (r(p:p) == achar(10)) p = p + 1
            end if
        end if
        r = r(1:p - 1)//w//r(p:)
    contains
        !> For each string of x, the index of the first one equal to it
        !> (by a hash table).
        subroutine first_alike(x, f)
            type(str_t), intent(in) :: x(:)
            integer, intent(out) :: f(:)
            integer, allocatable :: tab(:)
            integer :: m, h, sz, b
            sz = 4*size(x) + 7
            allocate (tab(0:sz - 1))
            tab = 0
            do m = 1, size(x)
                h = 0
                do b = 1, len(x(m)%s)
                    h = modulo(h*31 + iachar(x(m)%s(b:b)), sz)
                end do
                do
                    if (tab(h) == 0) then
                        tab(h) = m
                        f(m) = m
                        exit
                    end if
                    if (x(tab(h))%s == x(m)%s) then
                        f(m) = tab(h)
                        exit
                    end if
                    h = modulo(h + 1, sz)
                end do
            end do
        end subroutine first_alike
        !> Text x after what r has (nr), r made longer if it must be.
        subroutine add_text(x)
            character(*), intent(in) :: x
            character(:), allocatable :: bigger
            if (nr + len(x) > len(r)) then
                allocate (character(2*(nr + len(x))) :: bigger)
                bigger(1:nr) = r(1:nr)
                call move_alloc(bigger, r)
            end if
            r(nr + 1:nr + len(x)) = x
            nr = nr + len(x)
        end subroutine add_text
        !> Whether word x is in text y.
        logical function has_word(y, x)
            character(*), intent(in) :: y, x
            has_word = names_any(y, '|'//x//'|')
        end function has_word
        !> The entities of list x (line i) but the constants shared.
        function kept_entities(x, i) result(z)
            character(*), intent(in) :: x
            integer, intent(in) :: i
            character(:), allocatable :: z, e1
            integer :: b, f, lv, m
            logical :: listed
            z = ''
            b = 1
            lv = 0
            do f = 1, len(x) + 1
                if (f <= len(x)) then
                    select case (x(f:f))
                    case ('(', '[')
                        lv = lv + 1
                        cycle
                    case (')', ']')
                        lv = lv - 1
                        cycle
                    case (',')
                        if (lv /= 0) cycle
                    case default
                        cycle
                    end select
                end if
                e1 = trim(adjustl(x(b:f - 1)))
                b = f + 1
                listed = .false.
                do m = 1, size(keys)
                    if (kline(m) == i .and. keys(m)%s(index(keys(m)%s, ' :: ') + 4:) == e1) then
                        listed = .true.
                        if (.not. drop(m)) then
                            if (len(z) > 0) z = z//', '
                            z = z//e1
                        end if
                    end if
                end do
                if (.not. listed) then
                    if (len(z) > 0) z = z//', '
                    z = z//e1
                end if
            end do
        end function kept_entities
    end function with_constants

    !> Whether line x ends a program, module or procedure.
    logical function is_end(x)
        character(*), intent(in) :: x
        is_end = x == 'end' .or. index(x, 'end program') == 1 .or. index(x, 'end module') == 1 .or. &
                 index(x, 'end submodule') == 1 .or. index(x, 'end subroutine') == 1 .or. &
                 index(x, 'end function') == 1 .or. index(x, 'end block data') == 1
    end function is_end
    !> The name of the unit line x starts ('' if none); kd 1 for a module or
    !> block data, 0 else.
    function unit_head(x, kd) result(nm)
        character(*), intent(in) :: x
        integer, intent(out) :: kd
        character(:), allocatable :: nm, y
        integer :: b, e
        nm = ''
        kd = 0
        if (index(x, 'program ') == 1) then
            nm = trim(x(9:))
            return
        end if
        if (index(x, 'block data') == 1) then
            nm = 'block data'
            kd = 1
            return
        end if
        if ((index(x, 'module ') == 1 .and. index(x, 'module procedure') /= 1 .and. &
             index(x, 'module function') /= 1 .and. index(x, 'module subroutine') /= 1) .or. &
            index(x, 'submodule') == 1) then
            nm = trim(x(index(x, ' ', back=.true.) + 1:))
            kd = 1
            return
        end if
        y = ' '//x
        b = index(y, ' function ')
        e = len(' function ')
        if (b == 0) then
            b = index(y, ' subroutine ')
            e = len(' subroutine ')
        end if
        if (b == 0) return
        ! (Before it only prefixes and a type.)
        if (index(y(1:b), '=') > 0 .or. index(y(1:b), '::') > 0 .or. index(y(1:b), '''') > 0 .or. &
            index(y(1:b), '"') > 0) return
        y = y(b + e:)
        b = scan(y, '( ')
        if (b == 0) then
            nm = trim(y)
        else
            nm = y(1:b - 1)
        end if
    end function unit_head
    !> Whether the words of x are only intrinsics' and keywords' (ok), or
    !> those of also, and whether one is dp (needs).
    subroutine words_ok(x, ok, needs, also)
        character(*), intent(in) :: x
        logical, intent(inout) :: ok, needs
        !> More names allowed, "|a|b|".
        character(*), intent(in), optional :: also
        character(*), parameter :: known = '|integer|real|complex|logical|character|double|precision|'// &
            'parameter|kind|len|dp|huge|tiny|epsilon|int|nint|sqrt|exp|log|log10|atan|atan2|acos|asin|'// &
            'sin|cos|tan|abs|max|min|mod|reshape|selected_real_kind|selected_int_kind|cmplx|achar|char|'// &
            'iachar|ichar|ishft|ibset|ibclr|ior|iand|ieor|not|bit_size|digits|radix|range|precision|'// &
            'maxexponent|minexponent|e|d|'
        integer :: b, f
        character(:), allocatable :: wd
        b = 1
        do while (b <= len(x))
            if (x(b:b) == '''' .or. x(b:b) == '"') then
                f = index(x(b + 1:), x(b:b))
                if (f == 0) then
                    ok = .false.
                    return
                end if
                b = b + f + 1
            else if (name_start(x(b:b))) then
                f = b
                do while (f < len(x))
                    if (.not. name_char(x(f + 1:f + 1))) exit
                    f = f + 1
                end do
                wd = x(b:f)
                ! (Not an exponent or kind of a literal: 1.5e3_dp.)
                if (b > 1) then
                    if ((x(b - 1:b - 1) >= '0' .and. x(b - 1:b - 1) <= '9') .or. x(b - 1:b - 1) == '.') then
                        if (index(wd, '_') > 0) wd = wd(index(wd, '_', back=.true.) + 1:)
                        if (verify(wd(1:1), 'ed') == 0 .and. verify(wd(2:), '0123456789') == 0) wd = 'e'
                    end if
                end if
                if (b > 1) then
                    if (x(b - 1:b - 1) == '_') wd = x(b:f)
                end if
                if (index(known, '|'//wd//'|') == 0) then
                    ok = .false.
                    if (present(also)) ok = index(also, '|'//wd//'|') > 0
                    if (.not. ok) return
                end if
                if (wd == 'dp') needs = .true.
                b = f + 1
            else
                b = b + 1
            end if
        end do
    end subroutine words_ok

    !> Text t with the named constants that two or more procedures of the
    !> module of external procedures (pmod) define alike (the same name,
    !> type, attributes and value, one to a declaration on its own line)
    !> declared once in the module's specification part instead, which the
    !> procedures reach by host association; PRIVATE, so that a program
    !> using two such modules sees no clash. A procedure that defines one
    !> otherwise keeps its own, which hides the module's. Only constants
    !> whose declarations name intrinsics and constants moved before them
    !> (whose declarations in the same procedure must go too); not a name
    !> of a procedure of the module or one its specification part has, nor
    !> in a module with an IMPLICIT statement that types names, where a name
    !> used undeclared would come to mean the constant.
    function with_module_constants(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        type(str_t), allocatable :: ln(:), keys(:), names(:)
        integer, allocatable :: kline(:), kunit(:)
        logical, allocatable :: drop(:), taken(:)
        character(:), allocatable :: tl, w, spec, ent, nm, units, hoisted, decls, spec_text
        integer :: i, j, k, p, q, n, ms, mc, me, depth, cur, nunit, best, cnt, nk, lvl, nb
        logical :: ok, needs, changed, priv
        r = t
        if (len(pmod) == 0) return
        n = 1
        do p = 1, len(t)
            if (t(p:p) == achar(10)) n = n + 1
        end do
        allocate (ln(n))
        p = 1
        n = 0
        do while (p <= len(t))
            q = index(t(p:), achar(10))
            if (q == 0) q = len(t) - p + 2
            n = n + 1
            ln(n)%s = t(p:p + q - 2)
            p = p + q
        end do
        ! The module, its CONTAINS and its end.
        ms = 0
        mc = 0
        me = 0
        do i = 1, n
            if (ln(i)%s == 'module '//pmod) ms = i
            if (ln(i)%s == 'end module '//pmod) me = i
        end do
        if (ms == 0 .or. me <= ms) return
        depth = 0
        spec_text = ''
        priv = .false.
        do i = ms + 1, me - 1
            tl = trim(adjustl(ln(i)%s))
            if (len(tl) == 0) cycle
            if (tl(1:1) == '!') cycle
            if (depth == 0 .and. tl == 'contains') then
                mc = i
                exit
            end if
            if (is_end(tl)) then
                depth = depth - 1
            else if (len(unit_head(tl, k)) > 0) then
                depth = depth + 1
            end if
            if (depth == 0 .and. tl == 'private') priv = .true.
            spec_text = spec_text//' '//tl
        end do
        if (mc == 0) return
        ! The procedures' constants, and the names of the procedures.
        allocate (keys(0), names(0), kline(0), kunit(0))
        units = '|'
        depth = 0
        cur = 0
        nunit = 0
        do i = mc + 1, me - 1
            tl = trim(adjustl(ln(i)%s))
            if (len(tl) == 0) cycle
            if (tl(1:1) == '!') cycle
            if (index(tl, 'implicit ') == 1 .and. index(tl, 'implicit none') /= 1) return
            if (is_end(tl)) then
                depth = depth - 1
                cycle
            end if
            nm = unit_head(tl, k)
            if (len(nm) > 0) then
                depth = depth + 1
                units = units//nm//'|'
                if (depth == 1) then
                    nunit = nunit + 1
                    cur = nunit
                end if
                cycle
            end if
            if (depth /= 1) cycle
            p = index(tl, ' :: ')
            if (p == 0 .or. index(tl, '!') > 0 .or. tl(len(tl):len(tl)) == '&') cycle
            w = trim(ln(i - 1)%s)
            if (len(w) > 0) then
                if (w(len(w):len(w)) == '&') cycle
            end if
            spec = tl(1:p - 1)
            if (index(spec, ', parameter') == 0 .or. .not. is_decl_spec(spec)) cycle
            ent = tl(p + 4:)
            ! (One entity, with no CHARACTER literal.)
            lvl = 0
            ok = .true.
            do j = 1, len(ent)
                select case (ent(j:j))
                case ('(', '[')
                    lvl = lvl + 1
                case (')', ']')
                    lvl = lvl - 1
                case ('''', '"')
                    ok = .false.
                case (',')
                    if (lvl == 0) ok = .false.
                end select
            end do
            if (.not. ok .or. index(ent, '=') == 0 .or. index(ent, '=>') > 0) cycle
            nm = decl_names(ent)
            if (len(nm) < 2) cycle
            nm = nm(1:len(nm) - 1)
            keys = [keys, str_t(spec//' :: '//ent)]
            names = [names, str_t(nm)]
            kline = [kline, i]
            kunit = [kunit, cur]
        end do
        nk = size(keys)
        if (nk < 2) return
        ! Which to move: in turn, so that those a value names come first.
        allocate (drop(nk), taken(nk))
        drop = .false.
        taken = .false.
        hoisted = '|'
        decls = ''
        changed = .true.
        do while (changed)
            changed = .false.
            do i = 1, nk
                if (taken(i)) cycle
                nm = names(i)%s
                ! (The definitions of a name considered once, at its first.)
                if (any([(names(j)%s == nm, j=1, i - 1)])) cycle
                if (index(units, '|'//nm//'|') > 0 .or. names_any(spec_text, '|'//nm//'|')) then
                    taken = taken .or. [(names(j)%s == nm, j=1, nk)]
                    cycle
                end if
                ! The definition most procedures have, of those that may go.
                best = 0
                cnt = 0
                do j = i, nk
                    if (names(j)%s /= nm) cycle
                    ok = .true.
                    needs = .false.
                    w = keys(j)%s
                    p = index(w, ' :: ')
                    call words_ok(w(1:p - 1)//' '//w(p + 4 + len(nm):), ok, needs, hoisted)
                    if (.not. ok .or. needs) cycle
                    nb = 0
                    do k = j, nk
                        if (names(k)%s == nm .and. keys(k)%s == keys(j)%s) then
                            if (own_ok(k)) nb = nb + 1
                        end if
                    end do
                    if (nb > cnt) then
                        best = j
                        cnt = nb
                    end if
                end do
                ! (Not yet, if it names a constant not moved yet.)
                if (cnt < 2) cycle
                taken = taken .or. [(names(j)%s == nm, j=1, nk)]
                do k = best, nk
                    if (names(k)%s == nm .and. keys(k)%s == keys(best)%s) then
                        if (own_ok(k)) drop(k) = .true.
                    end if
                end do
                hoisted = hoisted//nm//'|'
                w = keys(best)%s
                p = index(w, ' :: ')
                if (priv) then
                    decls = decls//'    '//w//achar(10)
                else
                    decls = decls//'    '//w(1:p - 1)//', private'//w(p:)//achar(10)
                end if
                report = report//'constant   '//nm//': in module '//pmod//', for '//int_str(int(cnt, kind=i8))// &
                         ' procedures'//achar(10)
                changed = .true.
            end do
        end do
        if (len(decls) == 0) return
        r = ''
        do i = 1, n
            if (i == mc) r = r//decls
            if (any(drop .and. kline == i)) cycle
            r = r//ln(i)%s
            if (i < n) r = r//achar(10)
        end do
        if (t(len(t):len(t)) == achar(10)) r = r//achar(10)
    contains
        !> Whether definition k may go: each moved constant its declaration
        !> names is one whose definition in the same procedure goes.
        logical function own_ok(k) result(yes)
            integer, value :: k
            integer :: m, b
            character(:), allocatable :: v, h
            v = keys(k)%s
            b = index(v, ' :: ')
            v = v(1:b - 1)//' '//v(b + 4 + len(names(k)%s):)
            yes = .true.
            b = 2
            do while (b < len(hoisted))
                m = index(hoisted(b:), '|') + b - 1
                h = hoisted(b:m - 1)
                b = m + 1
                if (.not. names_any(v, '|'//h//'|')) cycle
                if (.not. any(drop .and. kunit == kunit(k) .and. [(names(m)%s == h, m=1, nk)])) then
                    yes = .false.
                    return
                end if
            end do
        end function own_ok
    end function with_module_constants

    !> Text t without the header line about units marked "copied" if none
    !> is (no unit copied as written, by the backend or by --partial).
    function with_copy_note(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        character(*), parameter :: hdr = '! Units marked "copied" are the source text as written.'//achar(10)
        integer :: p
        r = t
        if (index(t, '! sfort: copied') > 0 .or. index(t, '! sfort --partial: copied') > 0) return
        p = index(t, hdr)
        if (p > 0) r = t(1:p - 1)//t(p + len(hdr):)
    end function with_copy_note

    !> Text t with the units --partial copies: partial_head after its header
    !> comments, partial_tail at its end.
    function with_partial(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: p, q
        p = 1
        do while (p <= len(t))
            if (t(p:p) /= '!') exit
            q = index(t(p:), achar(10))
            if (q == 0) exit
            p = p + q
        end do
        r = t(1:p - 1)//partial_head//t(p:)
        if (allocated(partial_tail)) r = r//partial_tail
    end function with_partial

    !> Text t with the module sfort_kinds after its header comments, where
    !> what it has uses dp (kinds_used).
    function with_kinds(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r, m
        integer :: p, q
        r = t
        if (.not. kinds_used) return
        m = 'module sfort_kinds'//achar(10)// &
            '    ! The kind of DOUBLE PRECISION.'//achar(10)// &
            '    implicit none'//achar(10)// &
            '    private'//achar(10)// &
            '    integer, parameter, public :: dp = kind(1.0d0)'//achar(10)// &
            'end module sfort_kinds'//achar(10)//achar(10)
        ! (After the leading comment lines.)
        p = 1
        do while (p <= len(r))
            if (r(p:p) /= '!') exit
            q = index(r(p:), achar(10))
            if (q == 0) exit
            p = p + q
        end do
        if (p <= len(r)) then
            if (r(p:p) == achar(10)) p = p + 1
        end if
        r = r(1:p - 1)//m//r(p:)
    end function with_kinds

    !> IMPLICIT NONE as the backend writes it in unit u (0 for one of its
    !> own modules): with (TYPE, EXTERNAL) (inone_external), except in a
    !> unit that references a dummy procedure as a function, which gfortran
    !> rejects under IMPLICIT NONE (EXTERNAL) even when the dummy has the
    !> EXTERNAL attribute or an interface (docs/compiler-bugs.md).
    function inone(u) result(s)
        integer, value :: u
        character(:), allocatable :: s
        s = 'implicit none'
        if (.not. inone_external) return
        if (u > 0) then
            if (nodes(u)%kind == N_FUNCTION) then
                if (calls_dummy_fn(u)) return
            end if
        end if
        s = 'implicit none (type, external)'
    end function inone

    !> Whether procedure u references one of its dummies as a function.
    logical function calls_dummy_fn(u) result(yes)
        integer, value :: u
        yes = .false.
        if (nodes(u)%a == 0) return
        call scan(nodes(u)%a, .true.)
    contains
        recursive subroutine scan(n, top)
            integer, value :: n
            logical, intent(in) :: top
            integer :: j
            if (n <= 0 .or. n > size(nodes) .or. yes) return
            if (.not. top) then
                if (nodes(n)%kind == N_FUNCTION) return
                if (nodes(n)%kind == N_CALL .and. n <= size(ann)) then
                    if (ann(n)%callee == CALLEE_PROC .and. allocated(nodes(n)%name)) then
                        if (dummy_procedure(u, nodes(n)%name) .and. is_dummy(nodes(n)%name)) then
                            yes = .true.
                            return
                        end if
                    end if
                end if
                call scan(nodes(n)%a, .false.)
                call scan(nodes(n)%b, .false.)
                call scan(nodes(n)%c, .false.)
                call scan(nodes(n)%d, .false.)
                do j = 1, nkids(n)
                    call scan(kid(n, j), .false.)
                end do
            else
                do j = 1, nkids(u)
                    call scan(kid(u, j), .false.)
                end do
            end if
        end subroutine scan

        logical function is_dummy(nm) result(d)
            character(*), intent(in) :: nm
            integer :: k
            d = .false.
            do k = 1, nkids(nodes(u)%a)
                if (nodes(kid(nodes(u)%a, k))%name == nm) d = .true.
            end do
        end function is_dummy
    end function calls_dummy_fn

    !> s with each b in place of a.
    function replace_all(s, a, b) result(r)
        character(*), intent(in) :: s, a, b
        character(:), allocatable :: r
        integer :: i
        r = ''
        i = 1
        do while (i <= len(s))
            if (i + len(a) - 1 <= len(s)) then
                if (s(i:i + len(a) - 1) == a) then
                    r = r//b
                    i = i + len(a)
                    cycle
                end if
            end if
            r = r//s(i:i)
            i = i + 1
        end do
    end function replace_all

    !> EXTERNAL for each procedure unit u references (calls, or calls as a
    !> function) that has no interface there, which IMPLICIT NONE (TYPE,
    !> EXTERNAL) requires: a dummy procedure without an abstract interface,
    !> an external procedure of the file outside the module of procedures
    !> and the library modules, one outside the file (implicit_proc); not
    !> those u declares EXTERNAL
    !> already, nor u itself.
    subroutine put_externals(u)
        integer, value :: u
        character(:), allocatable :: names, list
        integer :: k
        if (.not. inone_external) return
        if (nodes(u)%kind /= N_FUNCTION .and. nodes(u)%kind /= N_PROGRAM) return
        names = '|'
        do k = 1, nkids(u)
            call scan_refs(kid(u, k))
        end do
        list = ''
        do while (len(names) > 1)
            k = index(names(2:), '|')
            if (len(list) > 0) list = list//', '
            list = list//names(2:k)
            names = names(k + 1:)
        end do
        if (len(list) > 0) call put('external :: '//list)
    contains
        recursive subroutine scan_refs(n)
            integer, value :: n
            integer :: j
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_FUNCTION, N_INTERFACE, N_DECL, N_TYPEDEF)
                return
            case (N_CALL_STMT)
                if (nodes(n)%a == 0) call consider(n)
            case (N_CALL)
                if (n <= size(ann)) then
                    if (ann(n)%callee == CALLEE_PROC) call consider(n)
                end if
            end select
            call scan_refs(nodes(n)%a)
            call scan_refs(nodes(n)%b)
            call scan_refs(nodes(n)%c)
            call scan_refs(nodes(n)%d)
            do j = 1, nkids(n)
                call scan_refs(kid(n, j))
            end do
        end subroutine scan_refs

        subroutine consider(n)
            integer, value :: n
            character(:), allocatable :: nm
            integer :: p
            nm = nodes(n)%name
            if (index(names, '|'//nm//'|') > 0) return
            if (nm == nodes(u)%name) return
            if (n <= size(ann)) then
                if (ann(n)%helper .or. ann(n)%callee == CALLEE_INTRINSIC .or. ann(n)%callee == CALLEE_STMT_FN) return
            end if
            if (.not. implicit_proc(u, nm)) return
            if (pdum_iface(u, nm) > 0) return
            p = file_procedure(u, nm)
            if (p > 0 .and. allocated(in_pmod)) then
                if (in_pmod(p)) return
            end if
            if (lib_unit(p) > 0) return
            if (declared_external(nm)) return
            names = names//nm//'|'
        end subroutine consider

        !> Whether u declares nm EXTERNAL already (in its declarations, or
        !> the implicit ones the backend wrote).
        logical function declared_external(nm) result(yes)
            character(*), intent(in) :: nm
            integer :: q, e
            yes = .false.
            if (allocated(ext_written)) yes = index(ext_written, '|'//nm//'|') > 0
            if (yes) return
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind /= N_DECL) cycle
                if (iand(nodes(kid(u, q))%ival, int(DECL_EXTERNAL, kind=i8)) == 0) cycle
                do e = 1, nkids(kid(u, q))
                    if (nodes(kid(kid(u, q), e))%name == nm) yes = .true.
                end do
            end do
        end function declared_external
    end subroutine put_externals

    !> Whether a dummy procedure of u has an abstract interface.
    logical function has_pdums(u) result(yes)
        integer, value :: u
        yes = .false.
        if (allocated(pdums)) yes = any(pdums%p == u)
    end function has_pdums

    !> Whether argument j of abstract interface f is INTENT(IN) (the last
    !> character of its part of the key).
    logical function iface_arg_in(f, j) result(yes)
        integer, value :: f, j
        character(:), allocatable :: k
        integer :: c, q
        yes = .false.
        k = aifaces(f)%key
        k = k(1:index(k, '=') - 1)//'|'
        do q = 1, j
            c = index(k, '|')
            if (c == 0) return
            k = k(c + 1:)
        end do
        c = index(k, '|')
        if (c < 2) return
        yes = k(c - 1:c - 1) == '1'
    end function iface_arg_in

    !> The abstract interface (index of aifaces) of dummy nm of procedure u,
    !> or 0.
    integer function pdum_iface(u, nm) result(f)
        integer, value :: u
        character(*), intent(in) :: nm
        integer :: q
        f = 0
        if (.not. allocated(pdums)) return
        do q = 1, size(pdums)
            if (pdums(q)%p /= u) cycle
            if (nodes(kid(nodes(u)%a, pdums(q)%j))%name == nm) then
                f = pdums(q)%iface
                return
            end if
        end do
    end function pdum_iface

    !> The abstract interface block (with a line before it), each made from
    !> the text written for the first procedure passed for it, renamed (and
    !> PURE as it is), or assumed; '' for none.
    function abstract_block() result(m)
        character(:), allocatable :: m, b
        integer :: f, q
        m = ''
        if (.not. allocated(aifaces)) return
        if (size(aifaces) == 0) return
        m = '    abstract interface'//achar(10)
        do f = 1, size(aifaces)
            if (f > 1) m = m//achar(10)
            if (aifaces(f)%assumed) then
                b = aifaces(f)%text
                q = index(b, '@@')
                do while (q > 0)
                    b = b(1:q - 1)//aifaces(f)%name//b(q + 2:)
                    q = index(b, '@@')
                end do
                report = report//'interface  '//aifaces(f)%name//': assumed'// &
                         trim(merge(', PURE', '      ', aifaces(f)%pure))//achar(10)
            else
                q = aifaces(f)%srcs(1)
                call add_interface(q, member_text(q)%s, b)
                b = rename_word(b, nodes(q)%name, aifaces(f)%name)
                ! (PURE only if every procedure passed for it is.)
                if (index(b, '        pure ') == 1) then
                    if (.not. all(make_pure(aifaces(f)%srcs))) b = '        '//b(14:)
                end if
                report = report//'interface  '//aifaces(f)%name//': as '//nodes(q)%name//achar(10)
            end if
            m = m//b
        end do
        m = m//'    end interface'//achar(10)
    contains
        !> s with each whole word a (outside quotes) replaced by b.
        function rename_word(s, a, b) result(r)
            character(*), intent(in) :: s, a, b
            character(:), allocatable :: r
            integer :: c, e
            character :: qt
            r = ''
            c = 1
            qt = ' '
            do while (c <= len(s))
                if (qt /= ' ') then
                    if (s(c:c) == qt) qt = ' '
                    r = r//s(c:c)
                    c = c + 1
                else if (s(c:c) == '"' .or. s(c:c) == "'") then
                    qt = s(c:c)
                    r = r//s(c:c)
                    c = c + 1
                else if (scan(s(c:c), 'abcdefghijklmnopqrstuvwxyz_') > 0) then
                    e = c
                    do while (e <= len(s))
                        if (scan(s(e:e), 'abcdefghijklmnopqrstuvwxyz0123456789_') == 0) exit
                        e = e + 1
                    end do
                    if (s(c:e - 1) == a) then
                        r = r//b
                    else
                        r = r//s(c:e - 1)
                    end if
                    c = e
                else
                    r = r//s(c:c)
                    c = c + 1
                end if
            end do
        end function rename_word
    end function abstract_block

    !> The characteristics of procedure q as a dummy procedure's interface
    !> would state them, as "key=name": its kind (function or subroutine)
    !> and result, each dummy's type, kind, rank, INTENT (as the backend
    !> writes it) and kind of shape (explicit, assumed-size, ...), which
    !> gfortran compares; name, words for those (iface_name). '' for one
    !> that cannot be an interface's model: not translated in the module,
    !> or with a dummy procedure, an alternate return, a result that is an
    !> array, a CHARACTER or derived type of its own.
    function iface_key(q) result(key)
        integer, value :: q
        character(:), allocatable :: key, nm, w, rn
        type(tinfo_t) :: t
        integer :: args, j
        key = ''
        if (q <= 0) return
        if (.not. in_pmod(q)) return
        args = nodes(q)%a
        if (nodes(q)%op == 1) then
            key = 'S'
            nm = 'sub'
        else
            rn = nodes(q)%name
            if (nodes(q)%b /= 0) rn = nodes(nodes(q)%b)%name
            t = name_tinfo(q, rn)
            if (t%rank /= 0) return
            w = type_word(t)
            if (len(w) == 0) return
            key = 'F'//w
            nm = w//'_fn'
        end if
        if (args > 0) then
            do j = 1, nkids(args)
                rn = nodes(kid(args, j))%name
                if (rn == '*' .or. dummy_procedure(q, rn)) then
                    key = ''
                    return
                end if
                t = name_tinfo(q, rn)
                w = type_word(t)
                if (len(w) == 0) then
                    key = ''
                    return
                end if
                key = key//'|'//w//achar(iachar('0') + t%rank)//shape_class(q, rn)// &
                      achar(iachar('0') + intent_of(q, rn))
                nm = nm//'_'//w
                if (t%rank > 0) nm = nm//'v'
            end do
        end if
        key = key//'='//nm
    end function iface_key

    !> A word for intrinsic type t, for interface names and keys: int, real,
    !> dp, cplx, zdp, log, char, or with the kind (real16); '' for one that
    !> is not known or is derived.
    function type_word(t) result(w)
        type(tinfo_t), intent(in) :: t
        character(:), allocatable :: w
        w = ''
        select case (t%ty)
        case (TT_INT)
            w = 'int'
        case (TT_REAL)
            w = 'real'
            if (t%kind == 8) then
                w = 'dp'
                return
            end if
        case (TT_COMPLEX)
            w = 'cplx'
            if (t%kind == 8) then
                w = 'zdp'
                return
            end if
        case (TT_LOGICAL)
            w = 'log'
        case (TT_CHAR)
            w = 'char'
            return
        case default
            return
        end select
        if (t%kind /= 4) w = w//int_str(int(t%kind, kind=i8))
    end function type_word

    !> The kind of shape dummy nm of procedure q is declared with: ' ' a
    !> scalar, 'e' explicit shape, 's' assumed size, 'a' assumed shape, 'd'
    !> deferred, 'c' a CHARACTER(*) scalar, '?' not found; explicit with
    !> bounds all literal constants, 'e' and the bounds (e1:2,), which
    !> gfortran compares too.
    function shape_class(q, nm) result(c)
        integer, value :: q
        character(*), intent(in) :: nm
        character(:), allocatable :: c
        character(:), allocatable :: lits
        integer :: k, st, e, sh, b, r
        c = ' '
        do k = 1, nkids(q)
            st = kid(q, k)
            if (nodes(st)%kind /= N_DECL) cycle
            do e = 1, nkids(st)
                if (nodes(kid(st, e))%name /= nm) cycle
                if (iand(nodes(st)%ival, int(DECL_LEN_STAR, kind=i8)) /= 0) c = 'c'
                sh = nodes(kid(st, e))%b
                if (sh == 0) sh = nodes(st)%b
                if (sh == 0) cycle
                if (iand(nodes(st)%ival, int(DECL_ALLOCATABLE + DECL_POINTER, kind=i8)) /= 0) then
                    c = 'd'
                    return
                end if
                c = 'e'
                lits = ''
                do b = 1, nkids(sh)
                    r = kid(sh, b)
                    if (nodes(r)%kind /= N_RANGE) then
                        if (nodes(r)%kind == N_INT) then
                            lits = lits//'1:'//nodes(r)%name//','
                        else
                            lits = '-'
                        end if
                        cycle
                    end if
                    if (nodes(r)%ival == 1) c = 's'
                    if (nodes(r)%b == 0 .and. nodes(r)%ival /= 1) c = 'a'
                    if (nodes(r)%a > 0 .and. nodes(r)%b > 0) then
                        if (nodes(nodes(r)%a)%kind == N_INT .and. nodes(nodes(r)%b)%kind == N_INT) then
                            lits = lits//nodes(nodes(r)%a)%name//':'//nodes(nodes(r)%b)%name//','
                            cycle
                        end if
                    end if
                    lits = '-'
                end do
                if (c == 'e' .and. index(lits, '-') == 0) c = 'e'//lits
                return
            end do
        end do
    end function shape_class

    !> The calls of dummy procedure f in procedure p (and its internal
    !> procedures), and whether as a function (as_fn 1) or subroutine (0);
    !> false where f is used otherwise (passed on, or both called and
    !> CALLed).
    logical function dummy_calls(p, f, calls, as_fn, pass_ok) result(ok)
        integer, value :: p
        character(*), intent(in) :: f
        integer, allocatable, intent(out) :: calls(:)
        integer, intent(out) :: as_fn
        !> Whether f may be passed on to procedures of the file.
        logical, intent(in), optional :: pass_ok
        !> (Nodes walked: a field may refer to a node met before, as one
        !> GO TO's target, and the walk must not go round.)
        logical, allocatable :: seen(:)
        allocate (calls(0))
        allocate (seen(size(nodes)))
        seen = .false.
        as_fn = -1
        ok = walk(p)
    contains
        recursive logical function walk(n) result(ok)
            integer, value :: n
            integer :: q
            ok = .true.
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            select case (nodes(n)%kind)
            case (N_DECL, N_ATTR, N_INTERFACE, N_DATA, N_USE)
                return
            case (N_NAME)
                if (nodes(n)%name == f) ok = .false.
                return
            case (N_CALL_STMT, N_CALL)
                if (nodes(n)%name == f) then
                    if (as_fn == -1) as_fn = merge(0, 1, nodes(n)%kind == N_CALL_STMT)
                    if (as_fn /= merge(0, 1, nodes(n)%kind == N_CALL_STMT)) then
                        ok = .false.
                        return
                    end if
                    calls = [calls, n]
                else if (present(pass_ok)) then
                    if (pass_ok .and. file_procedure(p, nodes(n)%name) > 0) then
                        do q = 1, nkids(n)
                            if (nodes(kid(n, q))%kind == N_NAME) then
                                if (nodes(kid(n, q))%name == f) cycle
                            end if
                            ok = walk(kid(n, q))
                            if (.not. ok) return
                        end do
                        return
                    end if
                end if
            end select
            if (n /= p) ok = walk(nodes(n)%a)
            if (ok) ok = walk(nodes(n)%b)
            if (ok) ok = walk(nodes(n)%c)
            if (ok) ok = walk(nodes(n)%d)
            do q = 1, nkids(n)
                if (.not. ok) return
                ok = walk(kid(n, q))
            end do
        end function walk
    end function dummy_calls

    !> The type of actual argument a of call n.
    function arg_type(n, a) result(r)
        integer, value :: n, a
        type(tinfo_t) :: r
        integer :: v
        r = tinfo_t()
        v = kid(n, a)
        if (v <= size(ann)) r = ann(v)
    end function arg_type

    !> Whether v is an array element (sequence associated with an array).
    logical function is_element(v) result(yes)
        integer, value :: v
        yes = .false.
        if (nodes(v)%kind == N_CALL) yes = callee_of(v) == CALLEE_NONE
        if (nodes(v)%kind == N_SUBSTR) yes = .true.
    end function is_element

    !> Whether p's calls of its dummy procedure number j fit the interface
    !> of procedure q: function or subroutine as q is, as many arguments,
    !> no keywords, each of the type of q's dummy, an array (or an element)
    !> for an array, a scalar for a scalar, a variable where q's dummy is
    !> not INTENT(IN). (F77 code passes a REAL array where a COMPLEX one is
    !> declared, which only an implicit interface allows.)
    logical function calls_fit(p, j, q) result(ok)
        integer, value :: p, j, q
        integer, allocatable :: calls(:)
        integer :: as_fn, c, a, args
        character(:), allocatable :: dn
        type(tinfo_t) :: t, d
        ok = .false.
        if (.not. dummy_calls(p, nodes(kid(nodes(p)%a, j))%name, calls, as_fn, .true.)) return
        if (as_fn == -1) then
            ok = .true.
            return
        end if
        if ((as_fn == 0) .neqv. (nodes(q)%op == 1)) return
        args = nodes(q)%a
        do c = 1, size(calls)
            if (args <= 0) then
                if (nkids(calls(c)) /= 0) return
                cycle
            end if
            if (nkids(calls(c)) /= nkids(args)) return
            do a = 1, nkids(args)
                if (nodes(kid(calls(c), a))%kind == N_KWARG) return
                dn = nodes(kid(args, a))%name
                d = name_tinfo(q, dn)
                t = arg_type(calls(c), a)
                if (type_word(t) /= type_word(d)) return
                if (d%rank > 0) then
                    if (t%rank == 0 .and. .not. is_element(kid(calls(c), a))) return
                    if (t%rank > 0 .and. t%rank /= d%rank .and. shape_class(q, dn) /= 's' .and. &
                        index(shape_class(q, dn), 'e') /= 1) return
                else if (t%rank > 0) then
                    return
                end if
                if (intent_of(q, dn) /= 1 .and. len(designator_base(kid(calls(c), a))) == 0) return
            end do
        end do
        ok = .true.
    end function calls_fit

    !> The interface assumed for dummy procedure number j of p, which no
    !> call of the file reaches (--procedure-interfaces=all), as key and
    !> text: PURE (not at --procedure-interfaces=functions, which assumes
    !> one only for a function), a function or subroutine as p calls it,
    !> each argument of
    !> the type and rank of what p passes (an array assumed-size), INTENT(IN)
    !> for a function's; for a subroutine's IN where every call passes a
    !> constant or an expression, OUT where every call passes a local
    !> variable p has not referenced before it, else INOUT. Nothing (key
    !> '') where p's calls disagree, pass it on, or pass what is not of an
    !> intrinsic type; at --procedure-interfaces=functions also where they
    !> pass an array: the actual function's dummy may be explicit-shape,
    !> x(2), and an interface's dummy must have its shape. At that level a
    !> subroutine's is assumed too, for a library whose users pass their own
    !> (their procedures then take its INTENTs, plan_lib_callbacks): IN for
    !> what p passes that cannot be changed, else INOUT (not OUT, which
    !> would claim more of the users' procedures); an array only where
    !> every call passes a whole explicit-shape array of p, alike, whose
    !> bounds are constants or names every call passes alike, so that the
    !> interface's dummy has those bounds, a2(a1) for x(n) with n passed
    !> first (the users' procedures declaring theirs so).
    !> The length of CHARACTER actual argument e of a call in procedure p,
    !> as text, where it is a constant: a literal's, or that of a variable
    !> or an element of an array declared with no length (1) or a literal
    !> one; '' otherwise.
    function char_arg_len(p, e) result(r)
        integer, value :: p, e
        character(:), allocatable :: r, nm
        integer :: k, st, q
        r = ''
        if (e <= 0) return
        select case (nodes(e)%kind)
        case (N_STR)
            r = int_str(int(str_length(quoted(nodes(e)%name)), kind=i8))
            return
        case (N_NAME, N_CALL)
            nm = nodes(e)%name
        case default
            return
        end select
        ! (Not a substring, a(i)(1:2): an element's arguments are subscripts.)
        if (nodes(e)%kind == N_CALL) then
            do q = 1, nkids(e)
                if (nodes(kid(e, q))%kind == N_RANGE) return
            end do
        end if
        do k = 1, nkids(p)
            st = kid(p, k)
            if (nodes(st)%kind /= N_DECL) cycle
            if (nodes(st)%op /= BASE_CHARACTER) cycle
            do q = 1, nkids(st)
                if (nodes(kid(st, q))%name /= nm) cycle
                if (iand(nodes(st)%ival, int(DECL_LEN_STAR + DECL_LEN_COLON, kind=i8)) /= 0) return
                if (nodes(st)%c == 0) then
                    r = '1'
                else if (nodes(nodes(st)%c)%kind == N_INT) then
                    r = nodes(nodes(st)%c)%name
                end if
                return
            end do
        end do
    end function char_arg_len

    recursive subroutine assumed_iface(p, j, key, text)
        integer, value :: p, j
        character(:), allocatable, intent(out) :: key, text
        character(:), allocatable :: f, nm, w, decls, uses, ty, adecls, bnd
        integer, allocatable :: calls(:), hows(:), rks(:)
        type(why_t), allocatable :: ws(:), bnds(:)
        integer :: c, n, a, k, how, rk, cl
        integer :: as_fn
        type(tinfo_t) :: t
        logical :: kuse
        kuse = .false.
        key = ''
        text = ''
        f = nodes(kid(nodes(p)%a, j))%name
        ! (At level 3 one passed on to procedures of the file too, whose
        ! dummies must then have the same interface: plan_proc_ifaces.)
        if (.not. dummy_calls(p, f, calls, as_fn, proc_iface_level == 3)) return
        if (size(calls) == 0) return
        n = nkids(calls(1))
        do c = 2, size(calls)
            if (nkids(calls(c)) /= n) return
        end do
        if (as_fn == 1) then
            t = name_tinfo(p, f)
            ty = type_word(t)
            if (len(ty) == 0 .or. ty == 'char') return
            key = 'F'//ty
            nm = ty//'_fn'
        else
            key = 'S'
            nm = 'sub'
        end if
        decls = ''
        adecls = ''
        uses = ''
        allocate (hows(n), rks(n), ws(n), bnds(n))
        do a = 1, n
            bnd = ''
            t = arg_type(calls(1), a)
            w = type_word(t)
            if (len(w) == 0) then
                key = ''
                return
            end if
            ! (CHARACTER: of the constant length every call passes, char1
            ! for character(len=1).)
            if (w == 'char') then
                w = ''
                do c = 1, size(calls)
                    if (c == 1) then
                        w = 'char'//char_arg_len(p, kid(calls(c), a))
                    else if ('char'//char_arg_len(p, kid(calls(c), a)) /= w) then
                        w = 'char'
                    end if
                end do
                if (w == 'char') then
                    key = ''
                    return
                end if
            end if
            ! (An array where any call passes one, assumed size: an element
            ! others pass is sequence associated with it, a scalar is not.)
            rk = 0
            do c = 1, size(calls)
                if (nodes(kid(calls(c), a))%kind == N_KWARG) then
                    key = ''
                    return
                end if
                t = arg_type(calls(c), a)
                if (type_word(t) /= w .and. .not. (type_word(t) == 'char' .and. index(w, 'char') == 1)) then
                    key = ''
                    return
                end if
                if (t%rank > 0) rk = 1
            end do
            if (rk > 0 .and. proc_iface_level == 3) then
                bnd = whole_bounds(a)
                if (len(bnd) == 0 .and. callback_assumed) then
                    ! (Assumed shape: every call passing an array of one
                    ! rank, not an element.)
                    t = arg_type(calls(1), a)
                    k = t%rank
                    do c = 2, size(calls)
                        t = arg_type(calls(c), a)
                        if (t%rank /= k) then
                            key = ''
                            return
                        end if
                    end do
                    if (k > 0) bnd = '('//repeat(':, ', k - 1)//':)'
                end if
                if (len(bnd) == 0) then
                    key = ''
                    return
                end if
            end if
            how = 0
            do c = 1, size(calls)
                t = arg_type(calls(c), a)
                if (rk == 1 .and. t%rank == 0 .and. .not. is_element(kid(calls(c), a))) then
                    key = ''
                    return
                end if
                k = arg_how(calls(c), a)
                if (c == 1) then
                    how = k
                else if (k == 1 .or. how == 1) then
                    how = 1
                else if (k /= how) then
                    how = 3
                end if
            end do
            if (as_fn == 1) how = 1
            if (proc_iface_level == 3 .and. how == 2) how = 3
            hows(a) = how
            rks(a) = rk
            ws(a)%s = w
            bnds(a)%s = bnd
            nm = nm//'_'//w
            if (rk > 0) nm = nm//'v'
        end do
        ! (A library's own procedure that fits: its INTENTs, so that its
        ! users may pass it.)
        if (proc_iface_level == 3 .and. as_fn /= 1) call fitting_intents()
        do a = 1, n
            how = hows(a)
            rk = rks(a)
            w = ws(a)%s
            bnd = bnds(a)%s
            cl = merge(1, 0, rk > 0)
            key = key//'|'//w//achar(iachar('0') + cl)//merge('s', ' ', rk > 0)//bnd//achar(iachar('0') + how)
            block
                character(:), allocatable :: dl
                dl = '            '//spec_of(w)//', intent('//trim(merge('in   ', 'out  ', how == 1))
                if (how == 3) dl = dl(1:len(dl) - 3)//'inout'
                dl = dl//') :: a'//int_str(int(a, kind=i8))
                if (rk > 0 .and. len(bnd) > 0) then
                    ! (After the scalars its bounds may name.)
                    adecls = adecls//dl//bnd//achar(10)
                else
                    if (rk > 0) dl = dl//'(*)'
                    decls = decls//dl//achar(10)
                end if
            end block
        end do
        decls = decls//adecls
        ! (Its own: PURE, which one made from procedures may not be; at
        ! level 3 not PURE.)
        key = trim(merge('A', 'I', proc_iface_level /= 3))//key//'='//nm
        ! (With assumed-shape dummies, only if every dummy of the file's
        ! procedures it is passed on to has the same interface: called
        ! through an implicit one, a procedure taking assumed-shape arrays
        ! would be given none.)
        if (index(key, '(:') > 0) then
            if (.not. onward_agree()) then
                key = ''
                return
            end if
        end if
        ! (Its text, the name put in by the caller, "@@".)
        text = '        pure '
        if (proc_iface_level == 3) text = '        '
        ! (A function's type on its result, declared after the USE that
        ! may name its kind, not in the prefix before it.)
        if (as_fn == 1) then
            text = text//'function @@('
            decls = '            '//spec_of(ty)//' :: r'//achar(10)//decls
        else
            text = text//'subroutine @@('
        end if
        do a = 1, n
            if (a > 1) text = text//', '
            text = text//'a'//int_str(int(a, kind=i8))
        end do
        text = text//')'
        if (as_fn == 1) text = text//' result(r)'
        text = text//achar(10)
        if (kuse) then
            text = text//'            use sfort_kinds, only: dp'//achar(10)
            kinds_used = .true.
        end if
        if (len(uses) > 0) text = text//'            use, intrinsic :: iso_fortran_env, only: '//uses(3:)//achar(10)
        text = text//'            implicit none'//achar(10)//decls//'        end '// &
               trim(merge('function  ', 'subroutine', as_fn == 1))//' @@'//achar(10)
    contains
        !> The type spec of word w, the kinds named from ISO_FORTRAN_ENV
        !> (added to uses).
        !> Whether each dummy procedure f is passed on to has the interface
        !> key (chain_assumed), as far as 8 deep.
        recursive logical function onward_agree() result(yes)
            character(:), allocatable :: k2, t2
            integer :: e2
            yes = .false.
            if (iface_depth > 8) return
            iface_depth = iface_depth + 1
            do e2 = 1, npe
                if (pe_kind(e2) /= 2 .or. pe_q(e2) /= p .or. pe_qj(e2) /= j) cycle
                if (pe_p(e2) == p .and. pe_j(e2) == j) cycle
                call chain_assumed(pe_p(e2), pe_j(e2), k2, t2, iface_depth)
                if (k2 /= key) then
                    iface_depth = iface_depth - 1
                    return
                end if
            end do
            iface_depth = iface_depth - 1
            yes = .true.
        end function onward_agree

        function spec_of(w) result(r)
            character(*), intent(in) :: w
            character(:), allocatable :: r
            if (index(w, 'char') == 1) then
                r = 'character(len='//w(5:)//')'
                return
            end if
            select case (w)
            case ('int'); r = 'integer'
            case ('real'); r = 'real'
            case ('log'); r = 'logical'
            case ('cplx'); r = 'complex'
            case ('dp')
                r = 'real(kind=real64)'
                if (dp_kinds) then
                    r = 'real(kind=dp)'
                    kuse = .true.
                else
                    call add_use('real64')
                end if
            case ('zdp')
                r = 'complex(kind=real64)'
                if (dp_kinds) then
                    r = 'complex(kind=dp)'
                    kuse = .true.
                else
                    call add_use('real64')
                end if
            case ('int8'); r = 'integer(kind=int64)'
                call add_use('int64')
            case ('int2'); r = 'integer(kind=int16)'
                call add_use('int16')
            case ('int1'); r = 'integer(kind=int8)'
                call add_use('int8')
            case ('real16'); r = 'real(kind=real128)'
                call add_use('real128')
            case ('cplx16'); r = 'complex(kind=real128)'
                call add_use('real128')
            case default
                r = 'integer'
                key = ''
            end select
        end function spec_of

        subroutine add_use(x)
            character(*), intent(in) :: x
            if (index(uses//', ', ', '//x//', ') == 0) uses = uses//', '//x
        end subroutine add_use


        !> How call n uses its actual argument a, for the INTENT: 1 a
        !> constant, an expression or an active DO variable, 2 a local
        !> variable not referenced before the call, 3 anything else.
        integer function arg_how(n, a) result(h)
            integer, value :: n, a
            integer :: v, q
            character(:), allocatable :: b
            v = kid(n, a)
            b = designator_base(v)
            h = 1
            if (len(b) == 0) return
            ! (A named constant, a dummy declared INTENT(IN), an active DO
            ! variable.)
            if (.not. arg_definable(p, v)) return
            if (arg_busy(n, a)) return
            h = 3
            if (nodes(v)%kind /= N_NAME) return
            do q = 1, nkids(nodes(p)%a)
                if (nodes(kid(nodes(p)%a, q))%name == b) return
            end do
            ! (A statement of p itself, the first to mention b.)
            do q = 1, nkids(p)
                select case (nodes(kid(p, q))%kind)
                case (N_DECL, N_ATTR, N_INTERFACE, N_DATA, N_USE, N_IMPLICIT_NONE, N_EQUIV, N_COMMON)
                    cycle
                end select
                if (kid(p, q) == n) then
                    h = 2
                    return
                end if
                if (mentions(kid(p, q), b)) return
            end do
        end function arg_how

        !> The bounds of the interface's dummy a, an array, as (a1, 3): '' if
        !> the calls do not each pass the same whole explicit-shape array
        !> of p (but for its name), whose bounds are integer constants or
        !> names each call passes as the same argument.
        function whole_bounds(a) result(s)
            integer, value :: a
            character(:), allocatable :: s, s1
            integer :: c
            s = ''
            do c = 1, size(calls)
                s1 = bounds_in(calls(c), a)
                if (len(s1) == 0) then
                    s = ''
                    return
                end if
                if (c > 1 .and. s1 /= s) then
                    s = ''
                    return
                end if
                s = s1
            end do
        end function whole_bounds

        !> whole_bounds for call n alone.
        function bounds_in(n, a) result(s)
            integer, value :: n, a
            character(:), allocatable :: s, b
            integer :: v, q, d, e, sh, k
            s = ''
            v = kid(n, a)
            if (nodes(v)%kind /= N_NAME) return
            sh = 0
            do q = 1, nkids(p)
                d = kid(p, q)
                if (nodes(d)%kind /= N_DECL) cycle
                do e = 1, nkids(d)
                    if (nodes(kid(d, e))%name /= nodes(v)%name) cycle
                    sh = nodes(kid(d, e))%b
                    if (sh == 0) sh = nodes(d)%b
                    if (iand(nodes(d)%ival, int(DECL_ALLOCATABLE + DECL_POINTER, kind=i8)) /= 0) return
                end do
            end do
            if (sh == 0) return
            if (nkids(sh) == 0) return
            b = '('
            do k = 1, nkids(sh)
                e = kid(sh, k)
                if (k > 1) b = b//', '
                if (nodes(e)%kind == N_RANGE) then
                    if (nodes(e)%ival == 1 .or. nodes(e)%a == 0 .or. nodes(e)%b == 0 .or. nodes(e)%c /= 0) return
                    if (len(bound_arg(n, nodes(e)%a)) == 0 .or. len(bound_arg(n, nodes(e)%b)) == 0) return
                    b = b//bound_arg(n, nodes(e)%a)//':'//bound_arg(n, nodes(e)%b)
                else
                    if (len(bound_arg(n, e)) == 0) return
                    b = b//bound_arg(n, e)
                end if
            end do
            s = b//')'
        end function bounds_in

        !> Bound x of an array call n passes, in the interface: an integer
        !> literal as written, a name as the dummy (a1) to which n passes
        !> that name; '' otherwise.
        function bound_arg(n, x) result(s)
            integer, value :: n, x
            character(:), allocatable :: s
            integer :: q, v
            type(tinfo_t) :: bt
            s = ''
            if (x <= 0) return
            select case (nodes(x)%kind)
            case (N_INT)
                s = nodes(x)%name
            case (N_NAME)
                do q = 1, nkids(n)
                    v = kid(n, q)
                    if (nodes(v)%kind /= N_NAME) cycle
                    if (nodes(v)%name /= nodes(x)%name) cycle
                    bt = arg_type(n, q)
                    if (type_word(bt) /= 'int' .or. bt%rank /= 0) cycle
                    s = 'a'//int_str(int(q, kind=i8))
                    return
                end do
            end select
        end function bound_arg

        !> hows from the subroutines of p's library (other than p) whose
        !> dummies have the interface's types and ranks (its name, nm): its
        !> users may pass them to p, so the interface and they must agree.
        !> By dummy: IN where all say IN, OUT where all say OUT, else INOUT,
        !> which those saying OUT then take (cb_intents; their callers pass
        !> variables there). Left as they are where none fits, where one
        !> gives a dummy no INTENT, where some say IN and others not, or
        !> where p's calls pass what cannot be changed to one not IN.
        subroutine fitting_intents()
            integer :: e, q, b, qa, nf, x
            integer, allocatable :: fits(:), got(:), uni(:)
            character(:), allocatable :: qn, rn, ww, its
            type(tinfo_t) :: qt
            if (iface_root <= 0) return
            allocate (fits(0))
            do e = 1, nkids(iface_root)
                q = kid(iface_root, e)
                if (q == p .or. nodes(q)%kind /= N_FUNCTION .or. nodes(q)%op /= 1) cycle
                if (lib_index(q) /= lib_index(p)) cycle
                if (lib_index(p) == 0 .and. whole_program) cycle
                qa = nodes(q)%a
                if (qa <= 0) cycle
                if (nkids(qa) /= n) cycle
                qn = 'sub'
                do b = 1, n
                    rn = nodes(kid(qa, b))%name
                    if (rn == '*') exit
                    if (dummy_procedure(q, rn)) exit
                    qt = name_tinfo(q, rn)
                    ww = type_word(qt)
                    if (len(ww) == 0) exit
                    qn = qn//'_'//ww
                    if (qt%rank > 0) qn = qn//'v'
                end do
                if (b <= n .or. qn /= nm) cycle
                fits = [fits, q]
            end do
            nf = size(fits)
            if (nf == 0) return
            allocate (got(nf*n), uni(n))
            do x = 1, nf
                do b = 1, n
                    got((x - 1)*n + b) = intent_for(fits(x), nodes(kid(nodes(fits(x))%a, b))%name)
                    if (got((x - 1)*n + b) == 0) return
                end do
            end do
            do b = 1, n
                if (all(got(b::n) == 1)) then
                    uni(b) = 1
                else if (any(got(b::n) == 1)) then
                    return
                else if (all(got(b::n) == 2)) then
                    uni(b) = 2
                else
                    uni(b) = 3
                end if
                if (uni(b) /= 1 .and. hows(b) == 1) return
            end do
            hows = uni
            its = ''
            do b = 1, n
                its = its//achar(iachar('0') + uni(b))
            end do
            if (.not. allocated(cb_intents)) allocate (cb_intents(size(nodes)))
            do x = 1, nf
                if (fits(x) > size(cb_intents)) cycle
                if (any(got((x - 1)*n + 1:x*n) /= uni)) cb_intents(fits(x))%s = its
            end do
        end subroutine fitting_intents

        !> The --library-module file (by number) node x is of, by its line;
        !> 0 for the file being written.
        integer function lib_index(x) result(k)
            integer, value :: x
            integer :: i
            k = 0
            if (.not. allocated(lib_modules) .or. x <= 0) return
            do i = 1, size(lib_modules)
                if (nodes(x)%line >= lib_modules(i)%first .and. nodes(x)%line <= lib_modules(i)%last) k = i
            end do
        end function lib_index
    end subroutine assumed_iface

    !> The external procedures declared PURE that are not so in the source
    !> (make_pure, unless --no-pure): each a procedure of the file
    !> in which nothing breaks the rules of a pure procedure. Its dummies
    !> have INTENT (a function's all IN), declared or inferred, and none is a
    !> procedure, POINTER or alternate return; no local variable is saved
    !> (SAVE, an initializer, DATA but for named constants); nothing defines
    !> a COMMON or module variable or passes one to a subroutine; no external
    !> I/O (PRINT, READ or WRITE but of an internal file, OPEN, ...), STOP
    !> or PAUSE, internal procedure, pointer assignment, image control; and
    !> every procedure it calls is pure: an intrinsic function, MVBITS or
    !> MOVE_ALLOC, a statement function, or a procedure of the file found
    !> pure that has an explicit interface where it is called (one of the
    !> module of procedures, or of interfaces). Calls make it a fixed point.
    subroutine plan_pure(root)
        integer, value :: root
        integer :: i, u, q, ncall
        logical :: changed
        logical, allocatable :: seen(:), ok(:)
        type(str_t), allocatable :: commons(:), why(:)
        character(:), allocatable :: blame, consts
        integer, allocatable :: callees(:), from(:)
        if (allocated(make_pure)) deallocate (make_pure)
        allocate (make_pure(size(nodes)), ok(size(nodes)), seen(size(nodes)), why(size(nodes)))
        make_pure = .false.
        ok = .false.
        if (no_pure) return
        allocate (callees(64), from(64))
        ncall = 0
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind /= N_FUNCTION) cycle
            if (index(nodes(u)%name, ' ') > 0 .or. is_block_data(u) .or. pruned(u) .or. .not. unit_ok(u)) cycle
            if (iand(nodes(u)%ival, int(FN_IMPURE, kind=i8)) /= 0) cycle
            blame = ''
            ok(u) = unit_may_be_pure(u)
            why(u)%s = blame
        end do
        ! (A procedure calling one not pure is not.)
        changed = .true.
        do while (changed)
            changed = .false.
            do q = 1, ncall
                if (.not. ok(from(q))) cycle
                if (callees(q) > 0) then
                    if (ok(callees(q))) cycle
                    why(from(q))%s = 'it calls '//nodes(callees(q))%name//', which is not'
                else
                    why(from(q))%s = 'it calls a procedure of the file without an explicit interface'
                end if
                ok(from(q)) = .false.
                changed = .true.
            end do
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            if (.not. ok(u)) then
                if (allocated(why(u)%s)) then
                    if (len(why(u)%s) > 0) report = report//'not pure   '//nodes(u)%name//': '//why(u)%s//achar(10)
                end if
                cycle
            end if
            if (iand(nodes(u)%ival, int(FN_PURE + FN_ELEMENTAL, kind=i8)) /= 0) cycle
            make_pure(u) = .true.
            report = report//'pure       '//nodes(u)%name//achar(10)
        end do
    contains
        !> Whether nothing in u itself keeps it from being pure (its calls of
        !> the file's procedures recorded in callees, 0 for one that cannot
        !> be pure where called).
        logical function unit_may_be_pure(u) result(yes)
            integer, value :: u
            integer :: args, k, j, st, e
            character(:), allocatable :: nm
            yes = .false.
            args = nodes(u)%a
            ! The dummies.
            if (args > 0) then
                do k = 1, nkids(args)
                    nm = nodes(kid(args, k))%name
                    blame = 'dummy '//nm
                    if (nm == '*') return
                    blame = 'dummy procedure '//nm
                    if (dummy_procedure(u, nm)) then
                        if (pdum_iface(u, nm) == 0) return
                        cycle
                    end if
                    j = intent_of(u, nm)
                    blame = 'dummy '//nm//' has no INTENT'
                    if (j == 0) return
                    blame = 'function dummy '//nm//' is not INTENT(IN)'
                    if (nodes(u)%op /= 1 .and. j /= 1) return
                end do
            end if
            ! Saved variables (DATA objects are SAVEd, but those that become
            ! named constants, consts).
            blame = 'DATA for a variable'
            consts = '|'
            if (.not. data_all_constants(u)) return
            blame = 'a saved variable'
            commons = [str_t ::]
            do k = 1, nkids(u)
                st = kid(u, k)
                select case (nodes(st)%kind)
                case (N_DECL)
                    if (iand(nodes(st)%ival, int(DECL_SAVE, kind=i8)) /= 0) then
                        do e = 1, nkids(st)
                            if (index(consts, '|'//nodes(kid(st, e))%name//'|') == 0) return
                        end do
                    end if
                    if (iand(nodes(st)%ival, int(DECL_PARAMETER, kind=i8)) == 0) then
                        do e = 1, nkids(st)
                            if (nodes(kid(st, e))%a /= 0 .and. &
                                index(consts, '|'//nodes(kid(st, e))%name//'|') == 0) return
                        end do
                    end if
                case (N_COMMON)
                    do e = 1, nkids(st)
                        do j = 1, nkids(kid(st, e))
                            commons = [commons, str_t(nodes(kid(kid(st, e), j))%name)]
                        end do
                    end do
                case (N_EQUIV)
                    blame = 'EQUIVALENCE with COMMON'
                    if (size(commons) > 0) return
                end select
            end do
            blame = ''
            seen = .false.
            yes = body_ok(u, u)
        end function unit_may_be_pure


        !> Whether every DATA set of u becomes named constants.
        logical function data_all_constants(u) result(yes)
            integer, value :: u
            type(dinit_t), allocatable :: keep_dinits(:)
            integer, allocatable :: keep_dsets(:)
            integer :: k, j, st
            if (allocated(dinits)) call move_alloc(dinits, keep_dinits)
            if (allocated(dsets)) call move_alloc(dsets, keep_dsets)
            call find_data_inits(u, .true.)
            yes = all(dinits%param)
            call init_constants(u)
            call lead_constants(u)
            do k = 1, size(dinits)
                consts = consts//dinits(k)%name//'|'
            end do
            do k = 1, nkids(u)
                st = kid(u, k)
                if (nodes(st)%kind /= N_DATA) cycle
                do j = 1, nkids(st)
                    if (.not. any(dsets == kid(st, j))) yes = .false.
                end do
            end do
            deallocate (dinits, dsets)
            if (allocated(keep_dinits)) call move_alloc(keep_dinits, dinits)
            if (allocated(keep_dsets)) call move_alloc(keep_dsets, dsets)
        end function data_all_constants

        !> Whether a name of u is a variable of COMMON or from outside u.
        logical function global(u, nm)
            integer, value :: u
            character(*), intent(in) :: nm
            integer :: q
            global = outer_variable(u, nm)
            if (global) return
            do q = 1, size(commons)
                if (commons(q)%s == nm) global = .true.
            end do
        end function global

        !> The variable designator n names (its base object), or ''.
        recursive function base_of(n) result(nm)
            integer, value :: n
            character(:), allocatable :: nm
            nm = ''
            if (n <= 0) return
            select case (nodes(n)%kind)
            case (N_NAME, N_CALL)
                nm = nodes(n)%name
            case (N_SUBSTR, N_COMPONENT, N_COINDEX)
                nm = base_of(nodes(n)%a)
            end select
        end function base_of

        !> Whether nothing in the tree of n (in unit u) keeps u from being pure.
        recursive logical function body_ok(n, u) result(yes)
            integer, value :: n, u
            integer :: q, p
            character(:), allocatable :: nm
            yes = .true.
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            ! (Output folded into an ERROR STOP.)
            if (allocated(dropped)) then
                if (n <= size(dropped)) then
                    if (dropped(n)) return
                end if
            end if
            yes = .false.
            blame = stmt_blame(n)
            select case (nodes(n)%kind)
            case (N_CONTAINS, N_IOCTL, N_PTR_ASSIGN, N_SYNC, N_LOCK, N_EVENT, N_COINDEX, N_ALLOCATE, N_DEALLOCATE, &
                  N_NULLIFY)
                return
            case (N_STOP)
                if (nodes(n)%ival /= 1) return
            case (N_PRINT, N_READ)
                if (nodes(n)%b == 0) return
                if (nodes(n)%b > size(ann)) return
                if (ann(nodes(n)%b)%ty /= TT_CHAR) return
                if (nodes(n)%kind == N_PRINT) then
                    if (global(u, base_of(nodes(n)%b))) return
                else
                    do q = 1, nkids(n)
                        if (global(u, base_of(kid(n, q)))) return
                    end do
                end if
            case (N_ASSIGN)
                if (global(u, base_of(nodes(n)%a))) return
            case (N_DO)
                if (global(u, base_of(nodes(n)%a))) return
            case (N_CALL_STMT)
                nm = nodes(n)%name
                if (n <= size(ann)) then
                    if (ann(n)%helper) return
                end if
                p = file_procedure(u, nm)
                if (p > 0) then
                    call note_callee(u, p)
                else if (pdum_iface(u, nm) > 0) then
                    if (impure_iface(pdum_iface(u, nm))) return
                    call note_iface(u, pdum_iface(u, nm))
                else if (nm /= 'mvbits' .and. nm /= 'move_alloc') then
                    return
                else if (dummy_procedure(u, nm)) then
                    return
                end if
                do q = 1, nkids(n)
                    if (global(u, base_of(kid(n, q)))) return
                    if (nodes(kid(n, q))%kind == N_KWARG) then
                        if (global(u, base_of(nodes(kid(n, q))%b))) return
                    end if
                end do
            case (N_CALL)
                if (n <= size(ann)) then
                    if (ann(n)%callee == CALLEE_PROC) then
                        p = file_procedure(u, nodes(n)%name)
                        if (p == 0 .and. pdum_iface(u, nodes(n)%name) > 0) then
                            if (impure_iface(pdum_iface(u, nodes(n)%name))) return
                            call note_iface(u, pdum_iface(u, nodes(n)%name))
                        else
                            if (p == 0) return
                            call note_callee(u, p)
                        end if
                    end if
                end if
            end select
            yes = body_ok(nodes(n)%a, u) .and. body_ok(nodes(n)%b, u) .and. body_ok(nodes(n)%d, u)
            if (.not. yes) return
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) yes = body_ok(nodes(n)%c, u)
            if (.not. yes) return
            do q = 1, nkids(n)
                if (.not. body_ok(kid(n, q), u)) then
                    yes = .false.
                    return
                end if
            end do
        end function body_ok

        !> What node n is blamed for, if it keeps its unit from being pure.
        function stmt_blame(n) result(b)
            integer, value :: n
            character(:), allocatable :: b
            select case (nodes(n)%kind)
            case (N_CONTAINS)
                b = 'internal procedures'
            case (N_IOCTL, N_PRINT, N_READ)
                b = 'I/O (line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
            case (N_STOP)
                b = 'STOP (line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
            case (N_ASSIGN, N_DO)
                b = 'it defines a COMMON or module variable (line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
            case (N_CALL_STMT)
                b = 'it calls '//nodes(n)%name//', or passes it a COMMON or module variable (line '// &
                    int_str(int(local_line(nodes(n)%line), kind=i8))//')'
            case (N_CALL)
                b = 'it calls '//nodes(n)%name//' (line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
            case (N_PTR_ASSIGN, N_ALLOCATE, N_DEALLOCATE, N_NULLIFY)
                b = 'pointers or allocation (line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
            case default
                b = 'line '//int_str(int(local_line(nodes(n)%line), kind=i8))
            end select
        end function stmt_blame

        !> A call in u of procedure p of the file: p must be pure, and have an
        !> explicit interface there (0 recorded where it has none).
        !> A call of a dummy procedure with abstract interface f: of each
        !> procedure it was made from (none for one assumed PURE).
        !> Whether abstract interface f is one assumed not PURE
        !> (--procedure-interfaces=functions): a call through it is not pure.
        logical function impure_iface(f) result(yes)
            integer, value :: f
            yes = aifaces(f)%assumed .and. .not. aifaces(f)%pure
        end function impure_iface

        subroutine note_iface(u, f)
            integer, value :: u, f
            integer :: q
            if (aifaces(f)%assumed) return
            do q = 1, size(aifaces(f)%srcs)
                call note_callee(u, aifaces(f)%srcs(q))
            end do
        end subroutine note_iface

        subroutine note_callee(u, p)
            integer, value :: u, p
            logical :: explicit
            explicit = .false.
            if (allocated(pmod)) then
                if (len(pmod) > 0) explicit = in_pmod(p)
            end if
            if (p == u) explicit = .true.
            if (ncall == size(from)) then
                from = [from, from]
                callees = [callees, callees]
            end if
            ncall = ncall + 1
            from(ncall) = u
            callees(ncall) = merge(p, 0, explicit)
        end subroutine note_callee
    end subroutine plan_pure

    !> `--error-stop`: each STOP of a procedure (not of the main program)
    !> made ERROR STOP, which ends the program as an error and may be in a
    !> pure procedure (F2018); only one that says an error, by a message
    !> folded into it or a code other than 0 (a STOP of neither ends the
    !> program normally, status 0). One without a code, or with code 1 (the
    !> status gfortran's ERROR STOP with a message gives), takes as its code
    !> the constant text that PRINT or WRITE to the standard output (list-
    !> directed or "(a)", unlabelled) just before it write, lines joined by
    !> NEW_LINE, blank lines at either end left out; those statements go
    !> (dropped, stop_msg: the lines, achar(10) between).
    subroutine plan_error_stop(root)
        integer, value :: root
        if (allocated(stop_msg)) deallocate (stop_msg)
        if (allocated(dropped)) deallocate (dropped)
        allocate (stop_msg(size(nodes)), dropped(size(nodes)))
        dropped = .false.
        if (.not. error_stop) return
        call visit(root, .false., '')
    contains
        recursive subroutine visit(n, in_proc, unit)
            integer, value :: n
            logical, value :: in_proc
            character(*), intent(in) :: unit
            integer :: j, c, q
            logical :: inner
            character(:), allocatable :: un, msg, one
            if (n <= 0) return
            inner = in_proc
            un = unit
            select case (nodes(n)%kind)
            case (N_FUNCTION)
                inner = .true.
                un = nodes(n)%name
            case (N_PROGRAM, N_MODULE)
                inner = .false.
                un = nodes(n)%name
            end select
            do j = 1, nkids(n)
                c = kid(n, j)
                if (nodes(c)%kind == N_STOP .and. inner) then
                    if (nodes(c)%ival /= 0) cycle
                    msg = ''
                    if (code_ok(nodes(c)%a) .and. nodes(c)%b == 0) then
                        ! (Its lines, newest first, achar(10) between; blank
                        ! lines at either end left out.)
                        msg = ''
                        q = j - 1
                        do while (q >= 1)
                            one = const_output(kid(n, q))
                            if (len(one) == 0) exit
                            if (.not. blank(one) .or. len(msg) > 0) then
                                if (len(msg) > 0) one = one//achar(10)
                                msg = one//msg
                            end if
                            q = q - 1
                        end do
                        do while (len(msg) > 0)
                            if (index(msg, achar(10)) == 0) exit
                            if (.not. blank(msg(1:index(msg, achar(10)) - 1))) exit
                            msg = msg(index(msg, achar(10)) + 1:)
                        end do
                        if (blank(msg)) msg = ''
                    end if
                    ! (An error: a message, or a code but 0; a STOP of none
                    ! ends the program normally, status 0, and stays.)
                    if (len(msg) == 0 .and. .not. error_code(nodes(c)%a)) cycle
                    nodes(c)%ival = 1
                    report = report//'error stop '//un//': line '//int_str(int(local_line(nodes(c)%line), kind=i8))
                    if (len(msg) > 0) then
                        stop_msg(c)%s = msg
                        do q = q + 1, j - 1
                            dropped(kid(n, q)) = .true.
                        end do
                        report = report//', its message folded'
                    end if
                    report = report//achar(10)
                    cycle
                end if
                call visit(c, inner, un)
            end do
            call visit(nodes(n)%a, inner, un)
            call visit(nodes(n)%b, inner, un)
        end subroutine visit
        !> Whether STOP's code e allows a folded message: none, or 1, the
        !> status gfortran gives ERROR STOP with a message.
        logical function code_ok(e)
            integer, value :: e
            code_ok = e == 0
            if (e == 0) return
            code_ok = nodes(e)%kind == N_INT .and. nodes(e)%name == '1'
        end function code_ok
        !> Whether expression x (const_output's) is a string of blanks.
        logical function blank(x)
            character(*), intent(in) :: x
            blank = len(x) == 0
            if (blank) return
            if (len(x) < 2) return
            blank = (x(1:1) == "'" .or. x(1:1) == '"') .and. x(len(x):len(x)) == x(1:1) .and. &
                    len_trim(x(2:len(x) - 1)) == 0
        end function blank
        !> Whether STOP code e says an error: one but 0 (a CHARACTER code,
        !> or a nonzero or non-literal INTEGER).
        logical function error_code(e)
            integer, value :: e
            error_code = .false.
            if (e == 0) return
            error_code = .not. (nodes(e)%kind == N_INT .and. verify(nodes(e)%name, '0') == 0)
        end function error_code
        !> The text p writes, as an expression, if it is a PRINT or WRITE of
        !> constant text alone to the standard output; else ''.
        function const_output(p) result(t)
            integer, value :: p
            character(:), allocatable :: t, f
            integer :: k
            t = ''
            if (nodes(p)%kind /= N_PRINT .or. nodes(p)%label /= 0) return
            if (nodes(p)%name == 'unformatted' .or. nodes(p)%c /= 0 .or. nodes(p)%d /= 0 .or. nodes(p)%op /= 0) return
            if (nkids(p) == 0) return
            if (nodes(p)%b /= 0) then
                if (nodes(nodes(p)%b)%kind /= N_INT) return
                if (nodes(nodes(p)%b)%name /= '6') return
            end if
            if (nodes(p)%a /= 0) then
                if (nodes(nodes(p)%a)%kind /= N_STR) return
                f = lower(replace_all(nodes(nodes(p)%a)%name, ' ', ''))
                if (f /= '(a)') return
            end if
            do k = 1, nkids(p)
                if (nodes(kid(p, k))%kind /= N_STR) then
                    t = ''
                    return
                end if
                if (nodes(kid(p, k))%b /= 0) then
                    t = ''
                    return
                end if
                if (k > 1) t = t//'//'
                t = t//expr_text(kid(p, k))
            end do
        end function const_output
    end subroutine plan_error_stop

    !> `--simple=comment`: which external procedures could be SIMPLE
    !> (make_simple; F2023 15.8.1): pure ones (in the source, or found so)
    !> that reference no variable of COMMON, of a module or of a host
    !> (named constants they may) and call only simple procedures: intrinsic
    !> functions, MVBITS, statement functions, and procedures of the file
    !> found simple (a fixed point). Not one with internal procedures, nor
    !> one that calls a dummy procedure.
    subroutine plan_simple(root)
        integer, value :: root
        integer :: i, u, q, ncall, j, st, e
        logical :: changed
        logical, allocatable :: ok(:), seen(:)
        type(str_t), allocatable :: why(:)
        character(:), allocatable :: commons
        integer, allocatable :: callees(:), from(:)
        if (allocated(make_simple)) deallocate (make_simple)
        allocate (make_simple(size(nodes)), ok(size(nodes)), seen(size(nodes)), why(size(nodes)))
        make_simple = .false.
        ok = .false.
        if (.not. simple_notes) return
        allocate (callees(64), from(64))
        ncall = 0
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind /= N_FUNCTION) cycle
            if (index(nodes(u)%name, ' ') > 0) cycle
            if (iand(nodes(u)%ival, int(FN_IMPURE, kind=i8)) /= 0) cycle
            if (iand(nodes(u)%ival, int(FN_PURE + FN_ELEMENTAL, kind=i8)) == 0) then
                if (.not. allocated(make_pure)) cycle
                if (.not. make_pure(u)) cycle
            end if
            commons = '|'
            do j = 1, nkids(u)
                st = kid(u, j)
                if (nodes(st)%kind /= N_COMMON) cycle
                do e = 1, nkids(st)
                    do q = 1, nkids(kid(st, e))
                        commons = commons//nodes(kid(kid(st, e), q))%name//'|'
                    end do
                end do
            end do
            why(u)%s = ''
            seen = .false.
            ok(u) = refs_ok(u, u, .false.)
            if (.not. ok(u)) report = report//'not simple '//nodes(u)%name//': '//why(u)%s//achar(10)
        end do
        ! (A procedure calling one not simple is not.)
        changed = .true.
        do while (changed)
            changed = .false.
            do q = 1, ncall
                if (.not. ok(from(q))) cycle
                if (ok(callees(q))) cycle
                ok(from(q)) = .false.
                report = report//'not simple '//nodes(from(q))%name//': it calls '//nodes(callees(q))%name// &
                         ', which is not'//achar(10)
                changed = .true.
            end do
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            if (.not. ok(u)) cycle
            make_simple(u) = .true.
            report = report//'simple     '//nodes(u)%name//achar(10)
        end do
    contains
        !> Whether nothing in the tree of n (of unit u) keeps u from being
        !> simple; decl, that n declares an entity (its name no reference).
        recursive logical function refs_ok(n, u, decl) result(yes)
            integer, value :: n, u
            logical, value :: decl
            integer :: k, p
            character(:), allocatable :: nm
            yes = .true.
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            yes = .false.
            select case (nodes(n)%kind)
            case (N_CONTAINS)
                why(u)%s = 'internal procedures'
                return
            case (N_COMMON, N_EQUIV, N_USE, N_IMPLICIT_NONE, N_INTERFACE)
                yes = .true.
                return
            case (N_NAME, N_CALL)
                nm = nodes(n)%name
                if (.not. decl .and. len(nm) > 0) then
                    if (outer_variable(u, nm) .or. index(commons, '|'//nm//'|') > 0) then
                        why(u)%s = 'it uses '//merge('the COMMON variable  ', 'the variable         ', &
                                   index(commons, '|'//nm//'|') > 0)
                        why(u)%s = trim(why(u)%s)//' '//nm//' (line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
                        if (index(commons, '|'//nm//'|') == 0) why(u)%s = why(u)%s//', of a module or host'
                        return
                    end if
                end if
                if (nodes(n)%kind == N_CALL) then
                    if (callee_of(n) == CALLEE_PROC) then
                        p = file_procedure(u, nm)
                        if (p == 0) then
                            why(u)%s = 'it calls '//nm//' (line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
                            return
                        end if
                        call note(u, p)
                    end if
                end if
            case (N_CALL_STMT)
                nm = nodes(n)%name
                p = file_procedure(u, nm)
                if (p > 0) then
                    call note(u, p)
                else if (nm /= 'mvbits' .or. dummy_procedure(u, nm)) then
                    why(u)%s = 'it calls '//nm//' (line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
                    return
                end if
            end select
            decl = nodes(n)%kind == N_DECL
            yes = refs_ok(nodes(n)%a, u, .false.) .and. refs_ok(nodes(n)%b, u, .false.) .and. &
                  refs_ok(nodes(n)%d, u, .false.)
            if (.not. yes) return
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) yes = refs_ok(nodes(n)%c, u, .false.)
            if (.not. yes) return
            do k = 1, nkids(n)
                if (.not. refs_ok(kid(n, k), u, decl .or. nodes(n)%kind == N_FUNCTION .and. n == u .and. &
                                  kid(n, k) == nodes(u)%a)) then
                    yes = .false.
                    return
                end if
            end do
        end function refs_ok

        subroutine note(u, p)
            integer, value :: u, p
            if (p == u) return
            if (ncall == size(from)) then
                from = [from, from]
                callees = [callees, callees]
            end if
            ncall = ncall + 1
            from(ncall) = u
            callees(ncall) = p
        end subroutine note
    end subroutine plan_simple

    !> `--elemental`: which external procedures of the module of procedures
    !> become ELEMENTAL (make_elemental). An elemental procedure (F2018
    !> 15.8) has scalar dummy data objects, neither POINTER nor ALLOCATABLE
    !> (no dummy procedures, no alternate returns), a scalar result, neither
    !> POINTER nor ALLOCATABLE, needs an explicit interface where it is
    !> referenced, and may not be an actual argument or a procedure pointer
    !> target. And so that the translation does what the source did: every
    !> reference gives only scalars (an array actual would make the
    !> reference elemental), and none is from a unit copied as written. Not
    !> recursive, and no dummy in a specification expression (allowed there
    !> only in an inquiry). With level 1 only PURE procedures.
    subroutine plan_elemental(root)
        integer, value :: root
        integer :: i, u, k
        logical, allocatable :: cand(:)
        character(:), allocatable :: why
        if (allocated(make_elemental)) deallocate (make_elemental)
        allocate (make_elemental(size(nodes)), cand(size(nodes)))
        make_elemental = .false.
        cand = .false.
        if (elemental_level == 0 .or. use_interfaces .or. .not. allocated(in_pmod)) return
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind /= N_FUNCTION) cycle
            if (index(nodes(u)%name, ' ') > 0 .or. is_block_data(u) .or. pruned(u) .or. .not. unit_ok(u)) cycle
            if (u > size(in_pmod)) cycle
            if (.not. in_pmod(u)) cycle
            if (iand(nodes(u)%ival, int(FN_ELEMENTAL + FN_RECURSIVE, kind=i8)) /= 0) cycle
            if (elemental_level == 1) then
                if (.not. make_pure(u) .and. iand(nodes(u)%ival, int(FN_PURE, kind=i8)) == 0) cycle
            end if
            why = shape_why(u)
            if (len(why) > 0) then
                report = report//'not elemental '//nodes(u)%name//': '//why//achar(10)
                cycle
            end if
            cand(u) = .true.
        end do
        ! (How each is referenced, everywhere.)
        do i = 1, nkids(root)
            u = kid(root, i)
            if (pruned(u)) cycle
            call refs_in(u, u, .not. unit_ok(u))
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            if (.not. cand(u)) cycle
            make_elemental(u) = .true.
            if (iand(nodes(u)%ival, int(FN_PURE, kind=i8)) /= 0 .or. make_pure(u)) then
                report = report//'elemental  '//nodes(u)%name//achar(10)
            else
                report = report//'impure elemental '//nodes(u)%name//achar(10)
            end if
        end do
    contains
        !> Why procedure u's dummies, result or declarations keep it from
        !> being elemental, or ''.
        function shape_why(u) result(w)
            integer, value :: u
            character(:), allocatable :: w, nm, res
            integer :: args, k, q, e, d
            type(tinfo_t) :: t
            w = ''
            args = nodes(u)%a
            if (args > 0) then
                do k = 1, nkids(args)
                    nm = nodes(kid(args, k))%name
                    if (nm == '*') then
                        w = 'an alternate return'
                        return
                    end if
                    if (dummy_procedure(u, nm)) then
                        w = 'dummy procedure '//nm
                        return
                    end if
                    t = name_tinfo(u, nm)
                    if (t%rank /= 0) then
                        w = 'dummy '//nm//' is an array'
                        return
                    end if
                end do
            end if
            res = ''
            if (nodes(u)%op /= 1) then
                res = nodes(u)%name
                if (nodes(u)%b /= 0) res = nodes(nodes(u)%b)%name
                t = name_tinfo(u, res)
                if (t%rank /= 0) then
                    w = 'the result is an array'
                    return
                end if
                if (nodes(u)%c == BASE_CHARACTER .and. nodes(u)%d /= 0) then
                    if (nodes(nodes(u)%d)%ival /= 0) then
                        w = 'the result has assumed or deferred length'
                        return
                    end if
                end if
            end if
            do q = 1, nkids(u)
                d = kid(u, q)
                if (nodes(d)%kind /= N_DECL) cycle
                do e = 1, nkids(d)
                    nm = nodes(kid(d, e))%name
                    if (.not. is_dummy(nm, args) .and. nm /= res) cycle
                    if (iand(nodes(d)%ival, int(DECL_POINTER + DECL_ALLOCATABLE, kind=i8)) /= 0) then
                        w = nm//' is a POINTER or ALLOCATABLE'
                        return
                    end if
                    if (nm == res .and. iand(nodes(d)%ival, int(DECL_LEN_STAR + DECL_LEN_COLON, kind=i8)) /= 0) then
                        w = 'the result has assumed or deferred length'
                        return
                    end if
                end do
                if (iand(nodes(d)%ival, int(DECL_PARAMETER, kind=i8)) /= 0) cycle
                ! (A dummy in a kind, length or bound.)
                if (names_dummy(nodes(d)%a, args) .or. names_dummy(nodes(d)%b, args) .or. names_dummy(nodes(d)%c, args)) then
                    w = 'a dummy in a specification expression (line '//int_str(int(local_line(nodes(d)%line), kind=i8))//')'
                    return
                end if
                do e = 1, nkids(d)
                    if (names_dummy(nodes(kid(d, e))%b, args)) then
                        w = 'a dummy in a specification expression (line '//int_str(int(local_line(nodes(d)%line), kind=i8))//')'
                        return
                    end if
                end do
            end do
        end function shape_why

        logical function is_dummy(x, args)
            character(*), intent(in) :: x
            integer, value :: args
            integer :: j
            is_dummy = .false.
            if (args <= 0) return
            do j = 1, nkids(args)
                if (nodes(kid(args, j))%name == x) is_dummy = .true.
            end do
        end function is_dummy

        !> Whether the tree of n names a dummy of argument list args.
        recursive logical function names_dummy(n, args) result(yes)
            integer, value :: n, args
            integer :: j
            yes = .false.
            if (n <= 0) return
            if (allocated(nodes(n)%name)) then
                if (is_dummy(nodes(n)%name, args)) then
                    yes = .true.
                    return
                end if
            end if
            yes = names_dummy(nodes(n)%a, args) .or. names_dummy(nodes(n)%b, args) .or. &
                  names_dummy(nodes(n)%c, args) .or. names_dummy(nodes(n)%d, args)
            if (yes) return
            do j = 1, nkids(n)
                if (names_dummy(kid(n, j), args)) then
                    yes = .true.
                    return
                end if
            end do
        end function names_dummy

        !> The references under n, in unit sc (copied: a unit copied as
        !> written, where any mention of a candidate rules it out): a
        !> candidate named other than as called with scalars is not one.
        recursive subroutine refs_in(n, sc, copied)
            integer, value :: n, sc
            logical, intent(in) :: copied
            integer :: j, p, a
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_DECL, N_USE, N_ACCESS, N_INTERFACE, N_TYPEDEF)
                if (.not. copied) return
            case (N_FUNCTION)
                if (n /= sc) then
                    call refs_in(n, n, copied)
                    return
                end if
            end select
            if (allocated(nodes(n)%name) .and. n /= sc) then
                p = 0
                if (copied) then
                    call rule_out_name(nodes(n)%name, 'a unit copied as written refers to it')
                else
                    p = file_procedure(sc, nodes(n)%name)
                end if
                if (p > 0) then
                    if (cand(p)) then
                        select case (nodes(n)%kind)
                        case (N_CALL, N_CALL_STMT)
                            if (p == sc) then
                                call rule_out(p, 'it is recursive')
                            else
                                do j = 1, nkids(n)
                                    a = kid(n, j)
                                    if (nodes(a)%kind == N_KWARG) a = nodes(a)%b
                                    if (a <= 0 .or. a > size(ann)) then
                                        call rule_out(p, 'a reference '//at_line(n))
                                    else if (ann(a)%rank /= 0) then
                                        call rule_out(p, 'an array argument '//at_line(n))
                                    end if
                                end do
                            end if
                        case (N_NAME)
                            if (p /= sc) call rule_out(p, 'it is an actual argument or a target '//at_line(n))
                        end select
                    end if
                end if
            end if
            call refs_in(nodes(n)%a, sc, copied)
            call refs_in(nodes(n)%b, sc, copied)
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) call refs_in(nodes(n)%c, sc, copied)
            call refs_in(nodes(n)%d, sc, copied)
            do j = 1, nkids(n)
                call refs_in(kid(n, j), sc, copied)
            end do
        end subroutine refs_in

        function at_line(n) result(t)
            integer, value :: n
            character(:), allocatable :: t
            t = '(line '//int_str(int(local_line(nodes(n)%line), kind=i8))//')'
        end function at_line

        subroutine rule_out(p, w)
            integer, value :: p
            character(*), intent(in) :: w
            if (.not. cand(p)) return
            cand(p) = .false.
            report = report//'not elemental '//nodes(p)%name//': '//w//achar(10)
        end subroutine rule_out

        subroutine rule_out_name(nm, w)
            character(*), intent(in) :: nm, w
            integer :: k2
            do k2 = 1, nkids(root)
                if (nodes(kid(root, k2))%kind /= N_FUNCTION) cycle
                if (nodes(kid(root, k2))%name == nm) call rule_out(kid(root, k2), w)
            end do
        end subroutine rule_out_name
    end subroutine plan_elemental

    !> The INTENT dummy nm of u has: declared, VALUE (as IN), or inferred:
    !> 1 IN, 2 OUT, 3 INOUT, 0 none (or POINTER).
    integer function intent_of(u, nm) result(k)
        integer, value :: u
        character(*), intent(in) :: nm
        integer :: q, st, e
        integer(i8) :: b
        k = 0
        do q = 1, nkids(u)
            st = kid(u, q)
            if (nodes(st)%kind /= N_DECL) cycle
            do e = 1, nkids(st)
                if (nodes(kid(st, e))%name /= nm) cycle
                b = nodes(st)%ival
                if (iand(b, int(DECL_POINTER, kind=i8)) /= 0) return
                if (iand(b, int(DECL_INTENT_IN + DECL_VALUE, kind=i8)) /= 0) then
                    k = 1
                    return
                end if
                if (iand(b, int(DECL_INTENT_OUT, kind=i8)) /= 0) then
                    k = 2
                    return
                end if
                if (iand(b, int(DECL_INTENT_INOUT, kind=i8)) /= 0) then
                    k = 3
                    return
                end if
            end do
        end do
        k = intent_for(u, nm)
    end function intent_of

    !> The interface body of procedure u, from the text written for it (t):
    !> its first statement, its USE statements (but of the module of
    !> interfaces), IMPLICIT NONE, the declarations of its dummies and
    !> result, and of the named constants those use; and its END.
    subroutine add_interface(u, t, got)
        integer, value :: u
        character(*), intent(in) :: t
        !> The body, returned rather than added to iface_text.
        character(:), allocatable, intent(out), optional :: got
        type(str_t), allocatable :: ln(:), spec(:), ents(:)
        logical, allocatable :: is_par(:), keep(:)
        character(:), allocatable :: line, body, used, nm
        integer :: p, q, k, e, args, first
        logical :: grew
        ! Its lines, continuations joined.
        allocate (ln(0))
        line = ''
        p = 1
        do while (p <= len(t))
            q = index(t(p:), achar(10))
            if (q == 0) q = len(t) - p + 2
            nm = trim(adjustl(t(p:p + q - 2)))
            p = p + q
            if (len(line) > 0) then
                if (len(nm) > 0) then
                    if (nm(1:1) == '&') nm = nm(2:)
                end if
                line = line//nm
            else
                line = nm
            end if
            if (len(line) > 0) then
                if (line(len(line):len(line)) == '&') then
                    line = line(1:len(line) - 1)
                    cycle
                end if
            end if
            if (len(line) > 0) then
                if (line(1:1) /= '!') ln = [ln, str_t(line)]
            end if
            line = ''
        end do
        if (size(ln) == 0) return
        ! Its specification part: USE, IMPLICIT and declarations.
        allocate (spec(0), ents(0), is_par(0))
        body = '        '//ln(1)%s//achar(10)
        first = 0
        do k = 2, size(ln)
            line = ln(k)%s
            if (starts(line, 'use ') .or. starts(line, 'use,')) then
                if (.not. starts(line, 'use '//pmod//',')) body = body//'            '//line//achar(10)
            else if (starts(line, 'implicit ')) then
                body = body//'            '//line//achar(10)
            else if (index(line, ' :: ') > 0 .and. (starts(line, 'integer') .or. starts(line, 'real') .or. &
                     starts(line, 'double precision') .or. starts(line, 'complex') .or. starts(line, 'logical') .or. &
                     starts(line, 'character') .or. starts(line, 'type(') .or. starts(line, 'external') .or. &
                     starts(line, 'dimension') .or. starts(line, 'procedure('))) then
                p = index(line, ' :: ')
                spec = [spec, str_t(line(1:p - 1))]
                ents = [ents, str_t(line(p + 4:))]
                is_par = [is_par, index(line(1:p - 1), 'parameter') > 0]
            else if (starts(line, 'intrinsic') .or. starts(line, 'save') .or. starts(line, 'data ') .or. &
                     starts(line, 'common') .or. starts(line, 'equivalence') .or. starts(line, 'namelist') .or. &
                     starts(line, 'parameter') .or. starts(line, 'import') .or. starts(line, 'format')) then
                ! (Other specification statements: the declarations go on
                ! after them.)
                continue
            else
                exit
            end if
        end do
        ! (An interface body has no host's IMPLICIT NONE: its own, where
        ! the procedure had its module's.)
        if (index(body, achar(10)//'            implicit ') == 0) body = body//'            '//inone(0)//achar(10)
        ! The dummies' and result's declarations, then the named constants
        ! they use (and those use).
        args = nodes(u)%a
        allocate (keep(size(spec)))
        keep = .false.
        used = ' '
        do k = 1, size(spec)
            if (is_par(k)) cycle
            ents(k)%s = only_entities(ents(k)%s, is_mine)
            if (len(ents(k)%s) > 0) then
                keep(k) = .true.
                used = used//words(spec(k)%s//' '//ents(k)%s)
            end if
        end do
        grew = .true.
        do while (grew)
            grew = .false.
            do k = 1, size(spec)
                if (.not. is_par(k) .or. keep(k)) cycle
                if (len(only_entities(ents(k)%s, is_used)) == 0) cycle
                keep(k) = .true.
                grew = .true.
                used = used//words(spec(k)%s//' '//ents(k)%s)
            end do
        end do
        do k = 1, size(spec)
            if (keep(k)) body = body//'            '//spec(k)%s//' :: '//ents(k)%s//achar(10)
        end do
        ! (A dummy procedure only called, or only given a type, which the
        ! body need not declare EXTERNAL, as calling it shows what it is.)
        line = ' '
        do k = 1, size(spec)
            if (keep(k) .and. index(spec(k)%s, 'external') > 0) line = line//words(ents(k)%s)
        end do
        nm = ''
        if (args > 0) then
            do k = 1, nkids(args)
                if (index(line, ' '//nodes(kid(args, k))%name//' ') > 0) cycle
                if (.not. dummy_procedure(u, nodes(kid(args, k))%name)) cycle
                if (pdum_iface(u, nodes(kid(args, k))%name) > 0) cycle
                if (len(nm) > 0) nm = nm//', '
                nm = nm//nodes(kid(args, k))%name
            end do
        end if
        if (len(nm) > 0) body = body//'            external :: '//nm//achar(10)
        e = len(ln(size(ln))%s)
        body = body//'        '//ln(size(ln))%s//achar(10)
        ! (The abstract interfaces its dummies have, from the module.)
        nm = ''
        do k = 1, size(pdums)
            if (pdums(k)%p /= u) cycle
            if (index(nm//',', ' '//aifaces(pdums(k)%iface)%name//',') > 0) cycle
            nm = nm//', '//aifaces(pdums(k)%iface)%name
        end do
        if (len(nm) > 0) then
            p = index(body, achar(10)//'            implicit ')
            if (p == 0) p = index(body, achar(10))
            body = body(1:p)//'            import ::'//nm(2:)//body(p:)
        end if
        ! (A note on the procedure, not on interfaces to it.)
        p = index(body, '  ! could be simple'//achar(10))
        do while (p > 0)
            body = body(1:p - 1)//body(p + 19:)
            p = index(body, '  ! could be simple'//achar(10))
        end do
        if (present(got)) then
            got = body
        else
            iface_text = [iface_text, str_t(body)]
        end if
    contains
        logical function starts(a, b)
            character(*), intent(in) :: a, b
            starts = .false.
            if (len(a) >= len(b)) starts = a(1:len(b)) == b
        end function starts

        !> Whether entity name x is a dummy or the result of u.
        logical function is_mine(x)
            character(*), intent(in) :: x
            integer :: j
            is_mine = x == nodes(u)%name .or. x == added_result(u)
            if (nodes(u)%b /= 0) is_mine = is_mine .or. x == nodes(nodes(u)%b)%name
            if (args > 0) then
                do j = 1, nkids(args)
                    if (nodes(kid(args, j))%name == x) is_mine = .true.
                end do
            end if
        end function is_mine

        logical function is_used(x)
            character(*), intent(in) :: x
            is_used = index(used, ' '//x//' ') > 0
        end function is_used

        !> The entities of list s (a declaration's, after ::) that ok keeps.
        function only_entities(s, ok) result(r)
            character(*), intent(in) :: s
            interface
                logical function ok(x)
                    character(*), intent(in) :: x
                end function ok
            end interface
            character(:), allocatable :: r
            integer :: c, d0, a
            character :: qt
            r = ''
            d0 = 0
            a = 1
            qt = ' '
            do c = 1, len(s) + 1
                if (c <= len(s)) then
                    if (qt /= ' ') then
                        if (s(c:c) == qt) qt = ' '
                        cycle
                    end if
                    if (s(c:c) == '"' .or. s(c:c) == "'") qt = s(c:c)
                    if (s(c:c) == '(') d0 = d0 + 1
                    if (s(c:c) == ')') d0 = d0 - 1
                    if (s(c:c) /= ',' .or. d0 /= 0) cycle
                end if
                if (ok(lead_name(adjustl(s(a:c - 1))))) then
                    if (len(r) > 0) r = r//', '
                    r = r//trim(adjustl(s(a:c - 1)))
                end if
                a = c + 1
            end do
        end function only_entities

        function lead_name(x) result(r)
            character(*), intent(in) :: x
            character(:), allocatable :: r
            integer :: c
            c = scan(x, ' (=*')
            if (c == 0) then
                r = x
            else
                r = x(1:c - 1)
            end if
        end function lead_name

        !> The names in text x, each as ' name '.
        function words(x) result(r)
            character(*), intent(in) :: x
            character(:), allocatable :: r
            integer :: c, b
            r = ''
            c = 1
            do while (c <= len(x))
                if (scan(x(c:c), 'abcdefghijklmnopqrstuvwxyz_') > 0) then
                    b = c
                    do while (c <= len(x))
                        if (scan(x(c:c), 'abcdefghijklmnopqrstuvwxyz0123456789_') == 0) exit
                        c = c + 1
                    end do
                    r = r//x(b:c - 1)//' '
                else if (x(c:c) == '"' .or. x(c:c) == "'") then
                    b = index(x(c + 1:), x(c:c))
                    if (b == 0) exit
                    c = c + b + 1
                else
                    c = c + 1
                end if
            end do
            r = ' '//r
        end function words
    end subroutine add_interface

    !> Add procedure u (the cnt-th) to the table of the module's procedures
    !> by name, which grows by doubling.
    subroutine pm_add(u, cnt)
        integer, value :: u, cnt
        integer, allocatable :: old(:)
        integer :: q
        if (.not. allocated(pm_slot)) allocate (pm_slot(0))
        if (2*cnt > size(pm_slot)) then
            call move_alloc(pm_slot, old)
            allocate (pm_slot(max(64, 4*cnt)))
            pm_slot = 0
            do q = 1, size(old)
                if (old(q) > 0) call pm_put(old(q))
            end do
        end if
        call pm_put(u)
    contains
        subroutine pm_put(v)
            integer, value :: v
            integer :: h
            h = pm_hash(nodes(v)%name)
            do while (pm_slot(h) /= 0)
                h = merge(1, h + 1, h == size(pm_slot))
            end do
            pm_slot(h) = v
        end subroutine pm_put
    end subroutine pm_add

    !> The external procedure of the file named name that was a candidate
    !> for the module (pm_add), or 0.
    integer function pm_find(name) result(u)
        character(*), intent(in) :: name
        integer :: h
        u = 0
        if (.not. allocated(pm_slot)) return
        if (size(pm_slot) == 0) return
        h = pm_hash(name)
        do while (pm_slot(h) /= 0)
            if (nodes(pm_slot(h))%name == name) then
                u = pm_slot(h)
                return
            end if
            h = merge(1, h + 1, h == size(pm_slot))
        end do
    end function pm_find

    integer function pm_hash(name) result(h)
        character(*), intent(in) :: name
        integer :: q
        integer(i8) :: x
        x = 5381
        do q = 1, len(name)
            x = mod(x*33 + iachar(name(q:q)), 2147483647_i8)
        end do
        h = int(mod(x, int(size(pm_slot), kind=i8))) + 1
    end function pm_hash

    !> Whether unit u is in the lines of a library (--library-module); for
    !> plans made before plan_libraries records lib_of.
    logical function library_lines(u) result(yes)
        integer, value :: u
        integer :: k
        yes = .false.
        if (.not. allocated(lib_modules) .or. u <= 0) return
        do k = 1, size(lib_modules)
            if (nodes(u)%line >= lib_modules(k)%first .and. nodes(u)%line <= lib_modules(k)%last) yes = .true.
        end do
    end function library_lines

    !> The library (lib_modules) unit u is of, or 0.
    integer function lib_unit(u) result(k)
        integer, value :: u
        k = 0
        if (.not. allocated(lib_of) .or. u <= 0) return
        if (u <= size(lib_of)) k = lib_of(u)
    end function lib_unit

    !> Whether unit u is outside the module of external procedures and
    !> refers to procedures of it.
    logical function pm_user(u) result(yes)
        integer, value :: u
        integer :: q
        yes = .false.
        if (len(pmod) == 0) return
        do q = 1, size(pm_unit)
            if (pm_unit(q) == u) then
                yes = len(pm_need(q)%s) > 1 .and. .not. in_pmod(u)
                return
            end if
        end do
    end function pm_user

    !> Whether nm, in unit u, refers to a procedure of the module of
    !> external procedures (so that u declares nothing of that name).
    logical function pm_ref(u, nm) result(yes)
        integer, value :: u
        character(*), intent(in) :: nm
        integer :: f
        yes = .false.
        if (u <= 0) return
        if (lib_unit(pm_find(nm)) > 0) then
            ! (A procedure of a library module.)
            yes = nm /= nodes(u)%name .and. names_procedure(u, nm)
            return
        end if
        if (.not. allocated(pmod)) return
        if (len(pmod) == 0) return
        ! (A dummy procedure declared PROCEDURE(name) instead.)
        yes = pdum_iface(u, nm) > 0
        if (yes) return
        f = pm_find(nm)
        if (f == 0) return
        if (.not. in_pmod(f)) return
        if (nm == nodes(u)%name) return
        yes = names_procedure(u, nm)
    end function pm_ref

    !> The names of the list s (separated by ", ") that no INTRINSIC
    !> statement of unit u lists: a name may be given the attribute only once.
    function not_declared_intrinsic(u, s) result(r)
        integer, value :: u
        character(*), intent(in) :: s
        character(:), allocatable :: r, nm
        integer :: i, j, k, st
        logical :: listed
        r = ''
        i = 1
        do while (i <= len(s))
            j = index(s(i:), ',')
            if (j == 0) then
                j = len(s) + 1
            else
                j = i + j - 1
            end if
            nm = trim(adjustl(s(i:j - 1)))
            i = j + 1
            listed = .false.
            do k = 1, nkids(u)
                st = kid(u, k)
                if (nodes(st)%kind /= N_ATTR) cycle
                if (any_kid_named(st, nm)) listed = .true.
            end do
            if (listed .or. len(nm) == 0) cycle
            if (len(r) > 0) r = r//', '
            r = r//nm
        end do
    contains
        logical function any_kid_named(st, nm)
            integer, value :: st
            character(*), intent(in) :: nm
            integer :: q
            any_kid_named = .false.
            do q = 1, nkids(st)
                if (.not. allocated(nodes(kid(st, q))%name)) cycle
                if (nodes(kid(st, q))%name == nm) any_kid_named = .true.
            end do
        end function any_kid_named
    end function not_declared_intrinsic

    !> What unit u of the file needs from the module of external procedures
    !> (USE of it; or, in it, INTRINSIC for intrinsics of its names).
    subroutine pm_uses(u, after_implicit)
        integer, value :: u
        logical, intent(in) :: after_implicit
        integer :: q
        character(:), allocatable :: s
        if (.not. after_implicit .and. allocated(lib_need)) then
            do q = 1, size(lib_need, dim=2)
                if (.not. allocated(lib_need(u, q)%s)) cycle
                s = lib_need(u, q)%s(2:len(lib_need(u, q)%s) - 1)
                do while (index(s, '|') > 0)
                    s(index(s, '|'):index(s, '|')) = ','
                end do
                call put('use '//lib_modules(q)%name//', only: '//replace_commas(s))
            end do
        end if
        if (.not. allocated(pmod)) return
        if (len(pmod) == 0) return
        do q = 1, size(pm_unit)
            if (pm_unit(q) /= u) cycle
            if (len(pm_need(q)%s) <= 1) return
            s = pm_need(q)%s(2:len(pm_need(q)%s) - 1)
            do while (index(s, '|') > 0)
                s(index(s, '|'):index(s, '|')) = ','
            end do
            s = replace_commas(s)
            if (use_interfaces) then
                if (.not. after_implicit) call put('use '//pmod//', only: '//s)
            else if (in_pmod(u) .and. after_implicit) then
                ! (Not the names the unit's own INTRINSIC statement lists.)
                s = not_declared_intrinsic(u, s)
                if (len(s) > 0) call put('intrinsic :: '//s)
            else if (.not. in_pmod(u) .and. .not. after_implicit) then
                call put('use '//pmod//', only: '//s)
            end if
            return
        end do
    contains
        function replace_commas(t) result(r)
            character(*), intent(in) :: t
            character(:), allocatable :: r
            integer :: c
            r = ''
            do c = 1, len(t)
                if (t(c:c) == ',') then
                    r = r//', '
                else
                    r = r//t(c:c)
                end if
            end do
        end function replace_commas
    end subroutine pm_uses

    !> Between units: the text written so far into written, but for its last
    !> line, which a comment may still be added to (put_comment).
    subroutine flush_out()
        character(:), allocatable :: t
        integer :: p, n
        if (len(out) < 2) return
        p = index(out(1:len(out) - 1), achar(10), back=.true.)
        if (p == 0) return
        n = len(written)
        do while (nwritten + p > n)
            n = 2*n
        end do
        if (n > len(written)) then
            allocate (character(n) :: t)
            t(1:nwritten) = written(1:nwritten)
            call move_alloc(t, written)
        end if
        written(nwritten + 1:nwritten + p) = out(1:p)
        nwritten = nwritten + p
        out = out(p + 1:)
    end subroutine flush_out

    ! ------------------------------------------------------------------ output
    subroutine index_lines()
        integer :: i, n
        n = 1
        do i = 1, len(src_text)
            if (src_text(i:i) == achar(10)) n = n + 1
        end do
        if (allocated(line_start)) deallocate (line_start)
        allocate (line_start(n + 1))
        nlines = 1
        line_start(1) = 1
        do i = 1, len(src_text)
            if (src_text(i:i) == achar(10)) then
                nlines = nlines + 1
                line_start(nlines) = i + 1
            end if
        end do
        line_start(nlines + 1) = len(src_text) + 2
    end subroutine index_lines

    function source_line(k) result(s)
        integer, value :: k
        character(:), allocatable :: s
        s = ''
        if (k < 1 .or. k > nlines) return
        s = src_text(line_start(k):min(line_start(k + 1) - 2, len(src_text)))
    end function source_line

    subroutine put_blank()
        out = out//achar(10)
    end subroutine put_blank

    subroutine put_comment(s)
        character(*), intent(in) :: s
        ! (A paragraph's first line starts a sentence.)
        if (len(out) /= cmt_end) cap_next = .true.
        out = out//repeat(' ', 4*depth)//cased(s)//achar(10)
        cmt_end = len(out)
    end subroutine put_comment

    !> Whether comment t (from its "!") is a directive: !$ (OpenMP, OpenACC),
    !> !dir$, !gcc$ and the like.
    logical function directive_comment(t) result(yes)
        character(*), intent(in) :: t
        character(:), allocatable :: x
        yes = .false.
        if (len(t) < 2) return
        if (t(1:1) /= '!') return
        if (t(2:2) == '$') then
            yes = .true.
            return
        end if
        x = lower(adjustl(t(2:)))
        yes = index(x, 'dir$') == 1 .or. index(x, 'gcc$') == 1 .or. index(x, 'dec$') == 1 .or. &
              index(x, 'ibm*') == 1 .or. index(x, 'acc$') == 1 .or. index(x, 'omp$') == 1
    end function directive_comment

    !> Comment s (from its "!"), in sentence case if sentence_comments and
    !> it has capitals only: in lower case but the first letter of each
    !> sentence (cap_next for its first); not a directive (!$, !dir$).
    function cased(s) result(r)
        character(*), intent(in) :: s
        character(:), allocatable :: r
        integer :: i, nup
        character(:), allocatable :: t
        r = s
        if (.not. sentence_comments) return
        if (len(s) < 2) return
        if (s(1:1) /= '!') return
        if (s(2:2) == '$') return
        t = adjustl(s(2:))
        if (index(lower(t), 'dir$') == 1 .or. index(lower(t), 'gcc$') == 1) return
        if (scan(s, 'abcdefghijklmnopqrstuvwxyz') > 0) return
        nup = 0
        do i = 1, len(s)
            if (s(i:i) >= 'A' .and. s(i:i) <= 'Z') nup = nup + 1
        end do
        if (nup < 2) return
        r = lower(s)
        do i = 2, len(r)
            if (r(i:i) >= 'a' .and. r(i:i) <= 'z') then
                if (cap_next) r(i:i) = achar(iachar(r(i:i)) - 32)
                cap_next = .false.
            else if (scan(r(i:i), '.?') > 0) then
                ! (A sentence ends at "." or "?" before a blank or the end.)
                if (i == len_trim(r)) then
                    cap_next = .true.
                else if (r(i + 1:i + 1) == ' ') then
                    cap_next = .true.
                end if
            end if
        end do
    end function cased

    !> A statement, indented, split with "&" when long, as a person would:
    !> after a comma or at a blank outside character literals, the next line
    !> indented further. Only where a part has no such place (a long
    !> literal or name) is it split inside it, the next line starting with
    !> "&" so that the statement continues right after it.
    !> Declaration s (indented by ind) joined to a line of the same type and
    !> attributes in the run of declarations just written (run_lines), the
    !> latest such, where the result is no longer than JOIN_WIDTH and s
    !> refers to nothing declared after that line (a bound, a length, a
    !> value); within a type's components, only to the line just before.
    !> Else s starts a line others may join to, or ends the run if it is not
    !> a declaration.
    logical function joined(ind, s) result(yes)
        character(*), intent(in) :: ind, s
        character(:), allocatable :: key, tail, ents, later
        integer :: p, m, i, j
        yes = .false.
        if (.not. allocated(run_lines)) call run_reset()
        p = index(s, ' :: ')
        if (p == 0 .or. no_join .or. .not. is_decl_spec(s(1:p - 1)) .or. index(s, '!') > 0 .or. &
            index(s, '&') > 0) then
            call run_reset()
            ! (A type's components follow.)
            run_ordered = type_head(s)
            return
        end if
        key = ind//s(1:p - 1)
        ents = s(p + 4:)
        ! (A function's result has a line of its own.)
        if (allocated(res_name)) then
            if (len(res_name) > 0) then
                if (index('|'//decl_names(ents), '|'//res_name//'|') > 0) then
                    call run_reset()
                    return
                end if
            end if
        end if
        ! (The run is still the end of out: nothing written since.)
        m = size(run_lines)
        tail = ''
        do i = 1, m
            tail = tail//run_lines(i)%s//achar(10)
        end do
        if (m > 0) then
            if (len(out) < len(tail)) then
                call run_reset()
            else if (out(len(out) - len(tail) + 1:) /= tail .or. run_keys(1)%s(1:len(ind)) /= ind .or. &
                     verify(run_keys(1)%s(len(ind) + 1:len(ind) + 1), ' ') == 0) then
                call run_reset()
            end if
            m = size(run_lines)
        end if
        do i = m, 1, -1
            if (run_ordered .and. i < m) exit
            if (run_keys(i)%s /= key) cycle
            if (len(run_lines(i)%s) + 2 + len(ents) > JOIN_WIDTH) exit
            later = '|'
            do j = i + 1, m
                later = later//run_names(j)%s(2:)
            end do
            if (names_any(ents, later)) exit
            out = out(1:len(out) - len(tail))
            run_lines(i)%s = run_lines(i)%s//', '//ents
            run_names(i)%s = run_names(i)%s//decl_names(ents)
            do j = 1, m
                out = out//run_lines(j)%s//achar(10)
            end do
            yes = .true.
            return
        end do
        run_lines = [run_lines, str_t(ind//s)]
        run_keys = [run_keys, str_t(key)]
        run_names = [run_names, str_t('|'//decl_names(ents))]
    end function joined

    !> Whether the kind of DOUBLE PRECISION has a name in the unit being
    !> written: a named constant of its value that the source uses as a kind
    !> (rk = kind(1d0), wp = real64), or the dp of sfort_kinds; a literal
    !> 1.5d-3 is then written 1.5e-3_rk, the same value, whose kind follows
    !> the name (dp_literal).
    logical function named_dp()
        character(:), allocatable :: t, iso
        t = kind_text(TT_REAL, 8, cur_u, iso)
        named_dp = verify(t, '0123456789') /= 0
    end function named_dp

    !> Whether the kind of DOUBLE PRECISION is written as the dp of
    !> sfort_kinds in the unit being written, not a constant of its own
    !> (whose definition, kind(1d0), must stay as it is).
    logical function sfort_dp()
        character(:), allocatable :: t, iso
        t = kind_text(TT_REAL, 8, cur_u, iso)
        sfort_dp = len(iso) > 0
    end function sfort_dp

    !> A REAL literal t of kind k (4 or 8) whose value is exactly the
    !> largest, the smallest normal or the spacing at 1 of its kind, as
    !> huge(one), tiny(one) or epsilon(one): the quantity, not its value in
    !> one precision, so it stays right when the kind is changed; '' for
    !> any other value.
    function model_literal(t, k, one) result(s)
        character(*), intent(in) :: t, one
        integer, intent(in) :: k
        character(:), allocatable :: s
        integer :: ios
        real(4) :: v4
        real(8) :: v8
        s = ''
        if (k == 8) then
            read (t, *, iostat=ios) v8
            if (ios /= 0) return
            if (v8 == huge(v8)) s = 'huge('//one//')'
            if (v8 == tiny(v8)) s = 'tiny('//one//')'
            if (v8 == epsilon(v8)) s = 'epsilon('//one//')'
        else
            ! (Read as double first: a value beyond single is not one.)
            read (t, *, iostat=ios) v8
            if (ios /= 0) return
            if (v8 > 2*real(huge(v4), 8)) return
            read (t, *, iostat=ios) v4
            if (ios /= 0) return
            if (v4 == huge(v4)) s = 'huge('//one//')'
            if (v4 == tiny(v4)) s = 'tiny('//one//')'
            if (v4 == epsilon(v4)) s = 'epsilon('//one//')'
        end if
    end function model_literal

    !> DOUBLE PRECISION literal t (1.5d-3) written with the kind dp:
    !> 1.5e-3_dp, 2d0 as 2.0_dp; the same value, and it follows dp. The
    !> largest double, its smallest normal and its epsilon as huge(1.0_dp),
    !> tiny(1.0_dp), epsilon(1.0_dp) (model_literal).
    function dp_literal(t) result(s)
        character(*), intent(in) :: t
        character(:), allocatable :: s, m, ex
        integer :: c, i
        s = model_literal(t, 8, '1.0_'//kind_used(TT_REAL, 8))
        if (len(s) > 0) return
        c = scan(t, 'dD')
        m = t(1:c - 1)
        ex = t(c + 1:)
        if (index(m, '.') == 0) m = m//'.0'
        if (m(len(m):len(m)) == '.') m = m//'0'
        s = m
        ! (The exponent, without + and leading zeros; none if 0.)
        i = 1
        if (len(ex) > 0) then
            if (ex(1:1) == '+' .or. ex(1:1) == '-') i = 2
        end if
        if (verify(ex(i:), '0') /= 0) then
            if (i == 2 .and. ex(1:1) == '-') then
                s = s//'e-'
            else
                s = s//'e'
            end if
            s = s//ex(i - 1 + verify(ex(i:), '0'):)
        end if
        s = s//'_'//kind_used(TT_REAL, 8)
    end function dp_literal

    !> Call e of intrinsic nm (arguments args, written s) by a specific
    !> name, as its generic: FLOAT(i) as REAL(i), DSQRT(x) as SQRT(x),
    !> AMAX0(i, j) as REAL(MAX(i, j)). The same where every argument has the
    !> type and kind the specific name takes (else s).
    function generic_call(e, nm, args, s) result(r)
        integer, value :: e
        character(*), intent(in) :: nm, args, s
        character(:), allocatable :: r, g, wrap
        integer :: ty, k, j, x
        type(tinfo_t) :: ti
        r = s
        wrap = ''
        select case (nm)
        case ('float'); g = 'real'; ty = TT_INT; k = 4
        case ('sngl'); g = 'real'; ty = TT_REAL; k = 8
        case ('ifix'); g = 'int'; ty = TT_REAL; k = 4
        case ('idint'); g = 'int'; ty = TT_REAL; k = 8
        case ('iabs', 'isign', 'idim', 'max0', 'min0'); ty = TT_INT; k = 4
        case ('amax0', 'amin0'); ty = TT_INT; k = 4; wrap = 'real'
        case ('max1', 'min1'); ty = TT_REAL; k = 4; wrap = 'int'
        case ('alog', 'alog10', 'amod', 'amax1', 'amin1'); ty = TT_REAL; k = 4
        case ('dabs', 'dsqrt', 'dexp', 'dlog', 'dlog10', 'dsin', 'dcos', 'dtan', 'dasin', 'dacos', 'datan', &
              'datan2', 'dsinh', 'dcosh', 'dtanh', 'dmod', 'dsign', 'ddim', 'dmax1', 'dmin1', 'idnint', 'dnint', 'dint')
            ty = TT_REAL; k = 8
        case ('cabs', 'csqrt', 'cexp', 'clog', 'csin', 'ccos'); ty = TT_COMPLEX; k = 4
        case ('cdabs', 'zabs', 'cdsqrt', 'zsqrt', 'cdexp', 'zexp', 'cdlog', 'zlog', 'cdsin', 'zsin', 'cdcos', 'zcos')
            ty = TT_COMPLEX; k = 8
        case default
            return
        end select
        if (.not. allocated(g)) then
            select case (nm)
            case ('iabs', 'dabs', 'cabs', 'cdabs', 'zabs'); g = 'abs'
            case ('dsqrt', 'csqrt', 'cdsqrt', 'zsqrt'); g = 'sqrt'
            case ('dexp', 'cexp', 'cdexp', 'zexp'); g = 'exp'
            case ('alog', 'dlog', 'clog', 'cdlog', 'zlog'); g = 'log'
            case ('alog10', 'dlog10'); g = 'log10'
            case ('dsin', 'csin', 'cdsin', 'zsin'); g = 'sin'
            case ('dcos', 'ccos', 'cdcos', 'zcos'); g = 'cos'
            case ('amod', 'dmod'); g = 'mod'
            case ('isign', 'dsign'); g = 'sign'
            case ('idim', 'ddim'); g = 'dim'
            case ('max0', 'amax0', 'max1', 'amax1', 'dmax1'); g = 'max'
            case ('min0', 'amin0', 'min1', 'amin1', 'dmin1'); g = 'min'
            case ('idnint'); g = 'nint'
            case ('dnint'); g = 'anint'
            case ('dint'); g = 'aint'
            case default; g = nm(2:)
            end select
        end if
        do j = 1, nkids(e)
            x = kid(e, j)
            if (nodes(x)%kind == N_KWARG) x = nodes(x)%a
            if (x > size(ann)) return
            if (ann(x)%ty /= ty .or. ann(x)%kind /= k) return
        end do
        ! (Not where the unit has an entity of the generic's name: MAX0 in
        ! a unit with a variable MAX.)
        ti = name_tinfo(cur_u, g)
        if (ti%ty /= TT_NONE) return
        if (len(wrap) > 0) then
            ti = name_tinfo(cur_u, wrap)
            if (ti%ty /= TT_NONE) return
        end if
        r = g//'('//args//')'
        if (len(wrap) > 0) r = wrap//'('//r//')'
    end function generic_call

    !> Whether c starts a name.
    logical function name_start(c)
        character, intent(in) :: c
        name_start = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
    end function name_start

    !> Whether c may be in a name.
    logical function name_char(c)
        character, intent(in) :: c
        name_char = name_start(c) .or. (c >= '0' .and. c <= '9') .or. c == '_'
    end function name_char

    !> Where the numeric literal constant starting at t(a:a), a digit, ends:
    !> digits, a fraction, an exponent (E, D or Q, a sign, digits) and a
    !> kind (_ and a name or digits); not the "." of an operator, 1.eq.d.
    integer function number_end(t, a) result(b)
        character(*), intent(in) :: t
        integer, intent(in) :: a
        integer :: c
        b = a
        do while (b < len(t))
            if (t(b + 1:b + 1) < '0' .or. t(b + 1:b + 1) > '9') exit
            b = b + 1
        end do
        if (b < len(t)) then
            if (t(b + 1:b + 1) == '.') then
                c = b + 1
                ! (1.eq.: an operator follows; 1.e5, 1.d0: an exponent.)
                if (c < len(t)) then
                    if (name_start(t(c + 1:c + 1)) .and. .not. exponent_at(c + 1)) return
                end if
                b = c
                do while (b < len(t))
                    if (t(b + 1:b + 1) < '0' .or. t(b + 1:b + 1) > '9') exit
                    b = b + 1
                end do
            end if
        end if
        if (b < len(t)) then
            if (exponent_at(b + 1)) then
                b = b + 1
                if (t(b + 1:b + 1) == '+' .or. t(b + 1:b + 1) == '-') b = b + 1
                do while (b < len(t))
                    if (t(b + 1:b + 1) < '0' .or. t(b + 1:b + 1) > '9') exit
                    b = b + 1
                end do
            end if
        end if
        if (b < len(t)) then
            if (t(b + 1:b + 1) == '_') then
                b = b + 1
                do while (b < len(t))
                    if (.not. name_char(t(b + 1:b + 1))) exit
                    b = b + 1
                end do
            end if
        end if
    contains
        !> Whether an exponent starts at t(q:q): its letter, then digits or
        !> a sign and digits.
        logical function exponent_at(q) result(yes)
            integer, intent(in) :: q
            integer :: s
            yes = .false.
            if (q >= len(t)) return
            if (index('eEdDqQ', t(q:q)) == 0) return
            s = q + 1
            if (t(s:s) == '+' .or. t(s:s) == '-') s = s + 1
            if (s > len(t)) return
            yes = t(s:s) >= '0' .and. t(s:s) <= '9'
        end function exponent_at
    end function number_end

    !> Whether text t names a word of list '|a|b|'.
    logical function names_any(t, list)
        character(*), intent(in) :: t, list
        integer :: a, b
        names_any = .false.
        if (len(list) < 2) return
        a = 1
        do while (a <= len(t))
            if (name_start(t(a:a))) then
                b = a
                do while (b < len(t))
                    if (.not. name_char(t(b + 1:b + 1))) exit
                    b = b + 1
                end do
                if (a == 1) then
                    if (index(list, '|'//lower(t(a:b))//'|') > 0) names_any = .true.
                else if (t(a - 1:a - 1) /= '%' .and. t(a - 1:a - 1) /= '_') then
                    if (index(list, '|'//lower(t(a:b))//'|') > 0) names_any = .true.
                end if
                if (names_any) return
                a = b + 1
            else if (t(a:a) >= '0' .and. t(a:a) <= '9') then
                ! (Not the exponent letter or kind of a number, 1.0d+00_rk.)
                a = number_end(t, a) + 1
            else if (t(a:a) == '''' .or. t(a:a) == '"') then
                b = index(t(a + 1:), t(a:a))
                if (b == 0) return
                a = a + b + 1
            else
                a = a + 1
            end if
        end do
    end function names_any

    !> The names entity list t declares, 'a|b|'.
    function decl_names(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: a, b, lvl
        r = ''
        a = 1
        lvl = 0
        do while (a <= len(t))
            if (lvl == 0 .and. name_start(t(a:a))) then
                b = a
                do while (b < len(t))
                    if (.not. name_char(t(b + 1:b + 1))) exit
                    b = b + 1
                end do
                r = r//lower(t(a:b))//'|'
                ! (To the next comma at depth 0.)
                a = b + 1
                do while (a <= len(t))
                    select case (t(a:a))
                    case ('(', '[')
                        lvl = lvl + 1
                    case (')', ']')
                        lvl = lvl - 1
                    case ('''', '"')
                        b = index(t(a + 1:), t(a:a))
                        if (b == 0) return
                        a = a + b
                    case (',')
                        if (lvl == 0) exit
                    end select
                    a = a + 1
                end do
            end if
            a = a + 1
        end do
    end function decl_names

    !> Statement t without a comment at its end.
    function no_comment(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: a
        character :: q
        q = ' '
        do a = 1, len(t)
            if (q /= ' ') then
                if (t(a:a) == q) q = ' '
            else if (t(a:a) == '''' .or. t(a:a) == '"') then
                q = t(a:a)
            else if (t(a:a) == '!') then
                r = trim(t(1:a - 1))
                return
            end if
        end do
        r = t
    end function no_comment

    !> The specification part of procedure u, as written in out from
    !> spec_from, in the order a reader looks for: the declarations of its
    !> dummy arguments first, in the order of the argument list, then the
    !> rest as written. What a dummy's declaration refers to (a named
    !> constant, a type, an interface) goes before it, and a declaration of
    !> dummies and other entities is split. Left as written where that
    !> could change its meaning: an IMPLICIT, USE or directive among them,
    !> or a dummy's declaration referring to an entity of another
    !> statement (PARAMETER, COMMON, ...).
    subroutine order_spec(u)
        integer, value :: u
        type(str_t), allocatable :: lines(:), txt(:), stm(:), nms(:)
        integer, allocatable :: cls(:), order(:)
        logical, allocatable :: done(:)
        character(:), allocatable :: seg, dums, pre, ind, st, ents, spec, dpart, lpart, rpart, nm, moved, kw, tail, rn
        integer :: i, j, k, p, n, ni, a, lvl, q, nd
        logical :: blk
        integer, parameter :: C_LOCAL = 0, C_DUMMY = 1, C_PINNED = 2, C_RESULT = 3
        if (spec_from < 0 .or. spec_from > len(out)) return
        if (nodes(u)%kind /= N_FUNCTION) return
        ! (rn: the result, given a RESULT, whose declaration comes next.)
        rn = ''
        if (allocated(res_name)) rn = res_name
        if (len(rn) > 0) then
            if (rn /= nodes(u)%name) rn = ''
        end if
        nd = 0
        if (nodes(u)%a /= 0) nd = nkids(nodes(u)%a)
        if (nd == 0 .and. len(rn) == 0) return
        dums = '|'
        do i = 1, nd
            dums = dums//lower(nodes(kid(nodes(u)%a, i))%name)//'|'
        end do
        seg = out(spec_from + 1:)
        if (len(seg) == 0) return
        ind = repeat(' ', 4*min(depth, 10))
        ! Its lines.
        allocate (lines(0))
        p = 1
        do while (p <= len(seg))
            q = index(seg(p:), achar(10))
            if (q == 0) return
            lines = [lines, str_t(seg(p:p + q - 2))]
            p = p + q
        end do
        ! Its statements, each with the comments before it.
        allocate (txt(0), stm(0), cls(0), nms(0))
        pre = ''
        i = 0
        n = size(lines)
        do while (i < n)
            i = i + 1
            st = lines(i)%s
            if (len_trim(st) == 0 .or. index(adjustl(st), '!') == 1) then
                if (index(adjustl(st), '!$') == 1 .or. index(adjustl(st), '!dir$') == 1 .or. &
                    index(adjustl(st), '!DIR$') == 1 .or. index(adjustl(st), '!gcc$') == 1) return
                pre = pre//st//achar(10)
                cycle
            end if
            if (len(st) <= len(ind)) return
            if (st(1:len(ind)) /= ind .or. st(len(ind) + 1:len(ind) + 1) == ' ') return
            moved = st//achar(10)
            st = no_comment(st(len(ind) + 1:))
            ! (Continuation lines.)
            do while (len(st) > 0)
                if (st(len(st):len(st)) /= '&') exit
                if (i >= n) return
                i = i + 1
                moved = moved//lines(i)%s//achar(10)
                st = st(1:len(st) - 1)//no_comment(adjustl(lines(i)%s))
                if (len(st) > 0) then
                    if (st(len(st):len(st)) == '&') cycle
                end if
                exit
            end do
            ! (A type or interface: to its END.)
            blk = type_head(st) .or. index(st, 'interface') == 1 .or. index(st, 'abstract interface') == 1 .or. &
                  index(st, 'enum,') == 1
            if (blk) then
                nm = ''
                if (type_head(st)) then
                    p = index(st, '::', back=.true.)
                    if (p > 0) then
                        nm = '|'//lower(trim(adjustl(st(p + 2:))))//'|'
                    else
                        nm = '|'//lower(trim(adjustl(st(5:))))//'|'
                    end if
                else if (index(st, 'interface ') == 1) then
                    nm = '|'//lower(trim(adjustl(st(10:))))//'|'
                else
                    nm = '|'
                end if
                do
                    if (i >= n) return
                    i = i + 1
                    moved = moved//lines(i)%s//achar(10)
                    if (len(lines(i)%s) > len(ind)) then
                        if (lines(i)%s(1:len(ind)) == ind .and. lines(i)%s(len(ind) + 1:len(ind) + 1) /= ' ') then
                            if (index(lines(i)%s(len(ind) + 1:), 'end') == 1) exit
                        end if
                    end if
                    ! (The names of the procedures of an interface.)
                    a = index(lines(i)%s, 'function ')
                    if (a == 0) a = index(lines(i)%s, 'subroutine ')
                    if (a > 0 .and. index(lines(i)%s, 'end ') == 0) then
                        a = a + index(lines(i)%s(a:), ' ')
                        q = scan(lines(i)%s(a:), '( ')
                        if (q > 0) nm = nm//lower(lines(i)%s(a:a + q - 2))//'|'
                    end if
                end do
                call add_item(pre//moved, st, C_LOCAL, nm)
                pre = ''
                cycle
            end if
            p = index(st, ' :: ')
            if (index(st, 'implicit') == 1 .or. index(st, 'use ') == 1 .or. index(st, 'use,') == 1) return
            if (p == 0) then
                call add_item(pre//moved, st, C_PINNED, '|')
            else if (.not. is_decl_spec(st(1:p - 1))) then
                call add_item(pre//moved, st, C_PINNED, '|')
            else
                spec = st(1:p - 1)
                ents = st(p + 4:)
                nm = '|'//decl_names(ents)
                ! (Of dummies, the result, others, or several: split.)
                dpart = ''
                lpart = ''
                rpart = ''
                a = 1
                lvl = 0
                do j = 1, len(ents) + 1
                    if (j <= len(ents)) then
                        select case (ents(j:j))
                        case ('(', '[')
                            lvl = lvl + 1
                            cycle
                        case (')', ']')
                            lvl = lvl - 1
                            cycle
                        case (',')
                            if (lvl /= 0) cycle
                        case default
                            cycle
                        end select
                    end if
                    tail = trim(adjustl(ents(a:j - 1)))
                    a = j + 1
                    if (index(dums, '|'//decl_names(tail)) > 0) then
                        if (len(dpart) > 0) dpart = dpart//', '
                        dpart = dpart//tail
                    else if (len(rn) > 0 .and. decl_names(tail) == rn//'|') then
                        rpart = tail
                    else
                        if (len(lpart) > 0) lpart = lpart//', '
                        lpart = lpart//tail
                    end if
                end do
                if (len(lpart) == 0 .and. len(rpart) == 0) then
                    call add_item(pre//moved, st, C_DUMMY, nm)
                else if (len(lpart) == 0 .and. len(dpart) == 0) then
                    call add_item(pre//moved, st, C_RESULT, nm)
                else if ((len(dpart) == 0 .and. len(rpart) == 0) .or. count_lines(moved) > 1 .or. &
                         index(moved, '!') > 0) then
                    call add_item(pre//moved, st, C_LOCAL, nm)
                else
                    if (len(lpart) > 0) &
                        call add_item(pre//ind//spec//' :: '//lpart//achar(10), spec//' :: '//lpart, C_LOCAL, &
                                      '|'//decl_names(lpart))
                    if (len(dpart) > 0) &
                        call add_item(ind//spec//' :: '//dpart//achar(10), spec//' :: '//dpart, C_DUMMY, &
                                      '|'//decl_names(dpart))
                    if (len(rpart) > 0) &
                        call add_item(ind//spec//' :: '//rpart//achar(10), spec//' :: '//rpart, C_RESULT, &
                                      '|'//decl_names(rpart))
                end if
            end if
            pre = ''
        end do
        ni = size(txt)
        if (count(cls == C_DUMMY) + count(cls == C_RESULT) == 0) return
        ! The order: each dummy's declaration (by its place in the argument
        ! list), after what it refers to; then the rest.
        allocate (done(ni), order(0))
        done = .false.
        moved = '|'
        do a = 1, nd
            nm = lower(nodes(kid(nodes(u)%a, a))%name)
            do k = 1, ni
                if (cls(k) == C_DUMMY .and. .not. done(k) .and. index(nms(k)%s, '|'//nm//'|') > 0) &
                    call visit(k)
            end do
        end do
        do k = 1, ni
            if (cls(k) == C_DUMMY .and. .not. done(k)) call visit(k)
        end do
        do k = 1, ni
            if (cls(k) == C_RESULT .and. .not. done(k)) call visit(k)
        end do
        ! (Unless what they refer to, declared here, is in another statement
        ! too: PARAMETER, COMMON, ...)
        kw = '|'
        do k = 1, ni
            if (cls(k) /= C_PINNED) kw = kw//nms(k)%s(2:)
        end do
        do k = 1, ni
            if (cls(k) /= C_PINNED) cycle
            if (names_any(stm(k)%s, both(moved, kw))) return
        end do
        do k = 1, ni
            if (.not. done(k)) order = [order, k]
        end do
        tail = ''
        do k = 1, size(order)
            tail = tail//txt(order(k))%s
        end do
        out = out(1:spec_from)//joined_lines(tail)//pre
        call run_reset()
    contains
        subroutine add_item(t, s, c, names)
            character(*), intent(in) :: t, s, names
            integer, intent(in) :: c
            txt = [txt, str_t(t)]
            stm = [stm, str_t(s)]
            cls = [cls, c]
            nms = [nms, str_t(names)]
        end subroutine add_item
        recursive subroutine visit(k)
            integer, intent(in) :: k
            integer :: m
            character(:), allocatable :: w
            done(k) = .true.
            ! (The words it refers to, but for its own names.)
            do m = 1, ni
                if (done(m) .or. cls(m) == C_PINNED) cycle
                if (names_any(stm(k)%s, nms(m)%s)) call visit(m)
            end do
            order = [order, k]
            w = refs_words(stm(k)%s)
            moved = moved//w
        end subroutine visit
        !> The names statement s refers to that may be an entity of another
        !> statement: not a dummy, nor a keyword.
        function refs_words(s0) result(r)
            character(*), intent(in) :: s0
            character(:), allocatable :: r, w
            integer :: x, y
            r = ''
            x = 1
            do while (x <= len(s0))
                if (name_start(s0(x:x))) then
                    y = x
                    do while (y < len(s0))
                        if (.not. name_char(s0(y + 1:y + 1))) exit
                        y = y + 1
                    end do
                    w = lower(s0(x:y))
                    if (x > 1) then
                        if (s0(x - 1:x - 1) == '%' .or. s0(x - 1:x - 1) == '_') w = ''
                    end if
                    if (len(w) > 0) then
                        if (index(dums, '|'//w//'|') == 0) r = r//w//'|'
                    end if
                    x = y + 1
                else if (s0(x:x) >= '0' .and. s0(x:x) <= '9') then
                    x = number_end(s0, x) + 1
                else if (s0(x:x) == '''' .or. s0(x:x) == '"') then
                    y = index(s0(x + 1:), s0(x:x))
                    if (y == 0) return
                    x = x + y + 1
                else
                    x = x + 1
                end if
            end do
        end function refs_words
        integer function count_lines(t)
            character(*), intent(in) :: t
            integer :: m
            count_lines = count([(t(m:m) == achar(10), m=1, len(t))])
        end function count_lines
        !> The names of list x ('|a|b|') that list y has too.
        function both(x, y) result(r)
            character(*), intent(in) :: x, y
            character(:), allocatable :: r, rest
            integer :: c
            r = '|'
            rest = x(2:)
            do while (len(rest) > 0)
                c = index(rest, '|')
                if (c == 0) exit
                if (c > 1) then
                    if (index(y, '|'//rest(1:c - 1)//'|') > 0) r = r//rest(1:c)
                end if
                rest = rest(c + 1:)
            end do
        end function both
        !> Text t with each declaration joined to the one before it where
        !> both have the same type and attributes and fit JOIN_WIDTH.
        function joined_lines(t) result(r)
            character(*), intent(in) :: t
            character(:), allocatable :: r, prev, ln, pk, lk
            integer :: x, y, z
            r = ''
            prev = ''
            pk = ''
            x = 1
            do while (x <= len(t))
                y = index(t(x:), achar(10))
                ln = t(x:x + y - 2)
                x = x + y
                lk = ''
                z = index(ln, ' :: ')
                if (z > 0 .and. index(ln, '!') == 0 .and. index(ln, '&') == 0) then
                    if (ln(1:len(ind)) == ind .and. ln(len(ind) + 1:len(ind) + 1) /= ' ') then
                        if (is_decl_spec(ln(len(ind) + 1:z - 1))) lk = ln(1:z - 1)
                    end if
                    ! (The result on a line of its own.)
                    if (len(rn) > 0) then
                        if (index('|'//decl_names(ln(z + 4:)), '|'//rn//'|') > 0) lk = '|result'
                    end if
                end if
                if (lk == '|result') then
                    if (len(prev) > 0 .or. len(pk) > 0) r = r//prev//achar(10)
                    r = r//ln//achar(10)
                    prev = ''
                    pk = ''
                    cycle
                end if
                if (len(lk) > 0 .and. lk == pk .and. len(prev) + 2 + len(ln) - z - 3 <= JOIN_WIDTH) then
                    prev = prev//', '//ln(z + 4:)
                    cycle
                end if
                if (len(prev) > 0 .or. len(pk) > 0) r = r//prev//achar(10)
                prev = ln
                pk = lk
            end do
            if (len(prev) > 0 .or. len(pk) > 0) r = r//prev//achar(10)
        end function joined_lines
    end subroutine order_spec

    !> No run of declarations to join to (joined).
    subroutine run_reset()
        run_lines = [str_t ::]
        run_keys = [str_t ::]
        run_names = [str_t ::]
        run_ordered = .false.
    end subroutine run_reset

    !> Whether line s starts a derived-type definition (TYPE :: t, TYPE, ...
    !> :: t, TYPE t), whose components keep their order.
    logical function type_head(s)
        character(*), intent(in) :: s
        type_head = .false.
        if (len(s) < 5) return
        if (s(1:4) /= 'type') return
        type_head = scan(s(5:5), ' ,:') > 0 .and. index(s, 'is (') == 0
    end function type_head

    !> Whether t (what comes before " :: ") is a type and attributes, or an
    !> attribute statement, whose entities may be listed together.
    logical function is_decl_spec(t)
        character(*), intent(in) :: t
        integer :: k
        character(len=20), parameter :: heads(13) = [character(len=20) :: 'integer', 'real', 'complex', &
            'logical', 'character', 'double precision', 'type(', 'class(', 'procedure(', 'external', &
            'intrinsic', 'public', 'private']
        is_decl_spec = .false.
        do k = 1, size(heads)
            if (len(t) >= len_trim(heads(k))) then
                if (t(1:len_trim(heads(k))) == trim(heads(k))) then
                    ! (Not a keyword that only starts another word.)
                    if (len(t) > len_trim(heads(k))) then
                        if (scan(t(len_trim(heads(k)) + 1:len_trim(heads(k)) + 1), '(,* ') == 0 .and. &
                            index(heads(k), '(') == 0) cycle
                    end if
                    is_decl_spec = .true.
                    return
                end if
            end if
        end do
    end function is_decl_spec

    subroutine put(s)
        character(:), allocatable :: ind
        character(*), intent(in) :: s
        integer :: i, n, b, bc, j, d, dc
        logical :: inside, inside_at_b
        character :: q
        ind = repeat(' ', 4*min(depth, 10))
        if (len(s) <= WRAP) then
            if (joined(ind, s)) return
            out = out//ind//s//achar(10)
            return
        end if
        call run_reset()
        i = 1
        q = ' '
        inside = .false.
        do
            if (len(s) - i + 1 <= WRAP) then
                ! (The last part.)
                if (i == 1) then
                    out = out//ind//s(i:)//achar(10)
                else if (inside) then
                    out = out//ind//'    &'//s(i:)//achar(10)
                else
                    out = out//ind//'    '//s(i:)//achar(10)
                end if
                exit
            end if
            ! Where to break in the next WRAP characters: a blank after a
            ! comma in the second half of the line, the one fewest
            ! parentheses deep (the last of those); else the last blank;
            ! outside character literals.
            b = 0
            bc = 0
            d = 0
            dc = huge(1)
            inside_at_b = .false.
            do j = i, i + WRAP - 3
                if (q /= ' ') then
                    if (s(j:j) == q) q = ' '
                else if (s(j:j) == '"' .or. s(j:j) == "'") then
                    q = s(j:j)
                else if (s(j:j) == '(' .or. s(j:j) == '[') then
                    d = d + 1
                else if (s(j:j) == ')' .or. s(j:j) == ']') then
                    d = d - 1
                else if (s(j:j) == ' ' .and. j > i) then
                    b = j
                    if (s(j - 1:j - 1) == ',' .and. j > i + WRAP/2 .and. d <= dc) then
                        bc = j
                        dc = d
                    end if
                end if
            end do
            if (bc > 0) b = bc
            if (b == 0) then
                ! (None: inside the part, the next line continuing it.)
                n = WRAP
                b = i + n - 1
                inside_at_b = .true.
            end if
            ! (The quote state after b, for the next part.)
            q = ' '
            do j = 1, b
                if (q /= ' ') then
                    if (s(j:j) == q) q = ' '
                else if (s(j:j) == '"' .or. s(j:j) == "'") then
                    q = s(j:j)
                end if
            end do
            ! (Not trimmed inside a literal, whose blanks are its own.)
            if (i == 1 .and. inside_at_b) then
                out = out//ind//s(i:b)
            else if (i == 1) then
                out = out//ind//trim(s(i:b))
            else if (inside .and. inside_at_b) then
                out = out//ind//'    &'//s(i:b)
            else if (inside) then
                out = out//ind//'    &'//trim(s(i:b))
            else if (inside_at_b) then
                out = out//ind//'    '//s(i:b)
            else
                out = out//ind//'    '//trim(s(i:b))
            end if
            if (inside_at_b) then
                out = out//'&'//achar(10)
            else
                out = out//' &'//achar(10)
            end if
            inside = inside_at_b
            i = b + 1
            ! (Blanks at a break go.)
            if (.not. inside) then
                do while (i <= len(s))
                    if (s(i:i) /= ' ') exit
                    i = i + 1
                end do
            end if
        end do
    end subroutine put

    function label_of(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        s = ''
        if (labelled(st)) s = int_str(int(nodes(st)%label, kind=i8))//' '
    end function label_of

    !> Whether statement st has a label that is written (one branched to,
    !> from its unit, by a branch not restructured away).
    logical function labelled(st)
        integer, value :: st
        integer :: l
        l = nodes(st)%label
        labelled = .false.
        if (l <= 0) return
        if (l > size(label_used)) then
            labelled = .true.
        else
            labelled = label_used(l)
            if (labelled .and. .not. keep_goto) labelled = label_live(l, unit_of(st))
        end if
    end function labelled

    !> label_used, from the statements that branch.
    subroutine find_used_labels()
        integer :: n, j, b, ios
        integer(i8) :: l
        if (allocated(label_used)) deallocate (label_used)
        allocate (label_used(99999))
        label_used = .false.
        if (allocated(ref_lab)) deallocate (ref_lab, ref_node, ref_unit, ref_done, first_ref, next_ref)
        allocate (ref_lab(64), ref_node(64), first_ref(99999))
        nref = 0
        first_ref = 0
        do n = 1, size(nodes)
            select case (nodes(n)%kind)
            case (N_GOTO)
                if (nodes(n)%op /= 1) call use_label(nodes(n)%ival)
                do j = 1, nkids(n)
                    call use_label(nodes(kid(n, j))%ival)
                end do
            case (N_ARITH_IF)
                do j = 1, nkids(n)
                    call use_label(nodes(kid(n, j))%ival)
                end do
            case (N_KWARG)
                ! (ERR=, END=, EOR= of any I/O statement, such as OPEN.)
                select case (nodes(n)%name)
                case ('err', 'end', 'eor')
                    b = nodes(n)%a
                    if (b > 0 .and. b <= size(nodes)) then
                        if (nodes(b)%kind == N_INT) then
                            ! (A literal: its value is its text.)
                            read (nodes(b)%name, *, iostat=ios) l
                            if (ios == 0) call use_label(l)
                            call use_label(nodes(b)%ival)
                        end if
                    end if
                end select
            end select
            b = nodes(n)%branches
            if (nodes(n)%kind == N_ACCESS) b = 0
            if (b > 0 .and. b <= size(nodes)) then
                do j = 1, nkids(b)
                    call use_label(nodes(kid(b, j))%ival)
                end do
            end if
        end do
        allocate (ref_unit(nref), ref_done(nref), next_ref(nref))
        ref_done = .false.
        do j = nref, 1, -1
            ref_unit(j) = unit_of(ref_node(j))
            next_ref(j) = first_ref(ref_lab(j))
            first_ref(ref_lab(j)) = j
        end do
    contains
        subroutine use_label(l)
            integer(i8), intent(in) :: l
            integer, allocatable :: t(:)
            if (l < 1 .or. l > size(label_used)) return
            label_used(l) = .true.
            if (n < fresh_start) return
            if (nref == size(ref_lab)) then
                allocate (t(2*nref))
                t(1:nref) = ref_lab(1:nref)
                call move_alloc(t, ref_lab)
                allocate (t(2*nref))
                t(1:nref) = ref_node(1:nref)
                call move_alloc(t, ref_node)
            end if
            nref = nref + 1
            ref_lab(nref) = int(l)
            ref_node(nref) = n
        end subroutine use_label
    end subroutine find_used_labels

    !> The Fortran backend: unit u, which cannot be translated, copied as
    !> written, with a comment saying why.
    subroutine copy_unit(u, what, reason)
        integer, value :: u
        character(*), intent(in) :: what
        !> Why, where not a failure of the typing.
        character(*), intent(in), optional :: reason
        integer :: k, w, saved
        character(:), allocatable :: why
        w = unit_why_node(u)
        why = unit_why(u)
        if (w /= 0) why = why//' (line '//int_str(int(local_line(nodes(w)%line), kind=i8))//')'
        if (present(reason) .and. unit_ok(u)) why = reason
        if (len(why) == 0) why = 'with its module'
        call comments_before(nodes(u)%line)
        call put_comment('! sfort: copied, '//why)
        saved = depth
        depth = 0
        ! (Its TYPEOF and CLASSOF declarations, F2023, with the type they
        ! stand for: gfortran has neither.)
        allocate (typeof_line(0), typeof_text(0))
        call typeof_lines(u)
        do k = nodes(u)%line, nodes(u)%end_line
            if (any(typeof_line == k)) then
                out = out//typeof_text(findloc(typeof_line, k, dim=1))%s//achar(10)
            else
                out = out//source_line(k)//achar(10)
            end if
        end do
        deallocate (typeof_line, typeof_text)
        ! (Its comments are in the text.)
        cmt_last = max(cmt_last, nodes(u)%end_line)
        depth = saved
        report = report//'copied     '//what//': '//why//achar(10)
        ! A module's submodules go with it.
        if (nodes(u)%kind == N_MODULE .and. nodes(u)%op == 0 .and. nodes(u)%d /= 0) then
            do k = 1, nkids(nodes(u)%d)
                pending_subs = [pending_subs, kid(nodes(u)%d, k)]
            end do
        end if
    end subroutine copy_unit

    !> The declarations of TYPEOF or CLASSOF in (copied) unit n and the units
    !> and constructs in it, their lines rewritten with the types: into
    !> typeof_line and typeof_text.
    recursive subroutine typeof_lines(n)
        integer, value :: n
        integer :: j, d, p, q, depthp
        character(:), allocatable :: line, low, spec
        do j = 1, nkids(n)
            d = kid(n, j)
            if (d <= 0) cycle
            if (nodes(d)%kind == N_DECL .and. nodes(d)%op /= BASE_TYPEOF .and. nodes(d)%line > 0) then
                line = source_line(nodes(d)%line)
                low = lower_text(line)
                p = index(low, 'typeof')
                if (p == 0) p = index(low, 'classof')
                if (p > 0) then
                    if (len_trim(low(1:p - 1)) == 0) then
                        ! (The ( ) after the keyword.)
                        q = index(low(p:), '(') + p - 1
                        depthp = 0
                        do while (q <= len(low))
                            if (low(q:q) == '(') depthp = depthp + 1
                            if (low(q:q) == ')') depthp = depthp - 1
                            if (depthp == 0) exit
                            q = q + 1
                        end do
                        spec = type_spec(nodes(d)%op, nodes(d)%a, nodes(d)%c, int(nodes(d)%ival), nodes(d)%name)
                        if (iand(nodes(d)%ival, int(DECL_CLASS, kind=i8)) /= 0 .and. index(spec, 'type(') == 1) &
                            spec = 'class('//spec(6:)
                        typeof_line = [typeof_line, nodes(d)%line]
                        typeof_text = [typeof_text, str_t(line(1:p - 1)//spec//line(q + 1:))]
                    end if
                end if
            end if
            call typeof_lines(d)
        end do
    end subroutine typeof_lines

    function lower_text(t) result(r)
        character(*), intent(in) :: t
        character(len(t)) :: r
        integer :: i
        r = t
        do i = 1, len(t)
            if (t(i:i) >= 'A' .and. t(i:i) <= 'Z') r(i:i) = achar(iachar(t(i:i)) + 32)
        end do
    end function lower_text

    subroutine note_unit(u, what)
        integer, value :: u
        character(*), intent(in) :: what
        if (u < 0) return
        report = report//'translated '//what//achar(10)
    end subroutine note_unit

    ! ------------------------------------------------------------------ units
    subroutine emit_program(u)
        integer, value :: u
        integer :: at
        call comments_before(nodes(u)%line)
        at = len(out)
        if (len(nodes(u)%name) > 0) call put('program '//nodes(u)%name)
        call trailing_comment(nodes(u)%line, at)
        depth = depth + 1
        call emit_body(u)
        call comments_before(nodes(u)%end_line)
        call intrinsic_clashes(u, at)
        depth = depth - 1
        if (len(nodes(u)%name) > 0) then
            call put('end program '//nodes(u)%name)
        else
            call put('end')
        end if
    end subroutine emit_program

    !> (--specifics) PUBLIC for the specific procedures of module m referenced
    !> from outside it, but those in a PUBLIC list already.
    subroutine specifics_public(m)
        integer, value :: m
        character(:), allocatable :: s, pre
        integer :: q, z, y, x
        logical :: listed
        if (.not. allocated(pub_keys)) return
        pre = nodes(m)%name//':'
        s = ''
        do q = 1, size(pub_keys)
            if (index(pub_keys(q)%s, pre) /= 1) cycle
            listed = .false.
            do z = 1, nkids(m)
                x = kid(m, z)
                if (nodes(x)%kind /= N_ACCESS .or. nodes(x)%ival == 1) cycle
                do y = 1, nkids(x)
                    if (pre//nodes(kid(x, y))%name == pub_keys(q)%s) listed = .true.
                end do
            end do
            if (listed) cycle
            if (len(s) > 0) s = s//', '
            s = s//pub_keys(q)%s(len(pre) + 1:)
        end do
        if (len(s) > 0) call put('public :: '//s)
    end subroutine specifics_public

    !> The Fortran backend: module m written as Fortran, with its comments, its
    !> specification part and the procedures that are kept.
    subroutine emit_module(m)
        integer, value :: m
        integer :: j, f, at, use_at
        logical :: any_proc
        call comments_before(nodes(m)%line)
        at = len(out)
        call put('module '//nodes(m)%name)
        call trailing_comment(nodes(m)%line, at)
        depth = depth + 1
        any_proc = .false.
        in_module = .true.
        enum_public_done = .false.
        access_mod = m
        cur_u = m
        use_need = '|'
        use_seen = '|'
        call find_data_inits(m, .false.)
        call emit_uses(m, use_at)
        ! (PRIVATE by default after its IMPLICIT statement, put_access.)
        mod_private = .false.
        if (.not. any([(nodes(kid(m, j))%kind == N_IMPLICIT_NONE .and. &
                         iand(int(nodes(kid(m, j))%ival), IMPLICIT_MAP) == 0, j=1, nkids(m))])) call put_access(m)
        do j = 1, nkids(m)
            if (nodes(kid(m, j))%kind == N_FUNCTION) then
                if (.not. pruned(kid(m, j))) any_proc = .true.
            else if (nodes(kid(m, j))%kind /= N_USE) then
                call emit_stmt(kid(m, j))
                if (nodes(kid(m, j))%kind == N_IMPLICIT_NONE) then
                    if (iand(int(nodes(kid(m, j))%ival), IMPLICIT_MAP) == 0) call put_access(m)
                end if
            end if
        end do
        deallocate (dinits, dsets)
        ! (The kind dp it USEs: its own, not passed on to its users.)
        call private_kinds()
        call add_uses(use_at)
        cur_u = 0
        call specifics_public(m)
        access_mod = 0
        in_module = .false.
        depth = depth - 1
        call note_unit(m, 'module '//nodes(m)%name)
        if (any_proc) then
            call put('contains')
            depth = depth + 1
            do j = 1, nkids(m)
                f = kid(m, j)
                if (nodes(f)%kind /= N_FUNCTION) cycle
                if (pruned(f)) then
                    cmt_last = max(cmt_last, nodes(f)%end_line)
                    call note_omitted(nodes(f)%name)
                    cycle
                end if
                call put_blank()
                if (unit_ok(f)) then
                    call emit_procedure(f)
                    call note_unit(f, 'procedure '//nodes(f)%name)
                else
                    call copy_unit(f, 'procedure '//nodes(f)%name)
                end if
            end do
            depth = depth - 1
        else
            ! (Its procedures all left out.)
            do j = 1, nkids(m)
                f = kid(m, j)
                if (nodes(f)%kind /= N_FUNCTION) cycle
                call note_omitted(nodes(f)%name)
                cmt_last = max(cmt_last, nodes(f)%end_line)
            end do
        end if
        use_seen = '|'
        call comments_before(nodes(m)%end_line)
        call put('end module '//nodes(m)%name)
    end subroutine emit_module

    !> The Fortran backend: procedure f written as Fortran: its prefixes,
    !> signature, specification part, statements and internal procedures.
    recursive subroutine emit_procedure(f)
        integer, value :: f
        character(:), allocatable :: h, what, saved_need, tp, rname, host_res, host_decl
        integer :: j, d, mark, at, saved_u, body_at
        logical :: give
        ! (Its prefix's kinds as in f, the USEs they need f's: head_need.)
        saved_u = cur_u
        if (.not. allocated(use_need)) use_need = '|'
        saved_need = use_need
        use_need = '|'
        cur_u = f
        h = ''
        tp = ''
        ! (A function without RESULT: one, name_res, unless a keyword
        ! argument has its name.)
        give = nodes(f)%op /= 1 .and. nodes(f)%b == 0 .and. .not. keep_results
        if (give) give = .not. kwarg_named(f, nodes(f)%name)
        if (.not. allocated(res_name)) res_name = ''
        if (.not. allocated(res_decl)) res_decl = ''
        if (.not. allocated(res_map)) res_map = '|'
        host_res = res_name
        host_decl = res_decl
        res_name = ''
        res_decl = ''
        if (iand(nodes(f)%ival, int(FN_IMPURE, kind=i8)) /= 0) h = h//'impure '
        if (iand(nodes(f)%ival, int(FN_PURE, kind=i8)) /= 0) h = h//'pure '
        if (iand(nodes(f)%ival, int(FN_ELEMENTAL, kind=i8)) /= 0) h = h//'elemental '
        if (iand(nodes(f)%ival, int(FN_RECURSIVE, kind=i8)) /= 0) h = h//'recursive '
        if (nodes(f)%c /= 0) then
            d = nodes(f)%d
            select case (nodes(f)%c)
            case (BASE_CHARACTER)
                tp = type_spec(BASE_CHARACTER, nodes(d)%a, nodes(d)%b, int(nodes(d)%ival), '')
            case (BASE_DERIVED)
                tp = 'type('//nodes(d)%name//')'
            case default
                tp = type_spec(nodes(f)%c, d, 0, 0, '')
            end select
            if (.not. give) h = h//tp//' '
        end if
        if (allocated(make_pure)) then
            if (f <= size(make_pure)) then
                if (make_pure(f)) h = 'pure '//h
            end if
        end if
        if (allocated(make_elemental)) then
            if (f <= size(make_elemental)) then
                if (make_elemental(f)) then
                    if (index(h, 'pure ') == 1) then
                        h = 'pure elemental '//h(6:)
                    else
                        h = 'impure elemental '//h
                    end if
                end if
            end if
        end if
        what = merge('subroutine', 'function  ', nodes(f)%op == 1)
        what = trim(what)
        h = h//what//' '//nodes(f)%name//'('
        do j = 1, nkids(nodes(f)%a)
            if (j > 1) h = h//', '
            h = h//nodes(kid(nodes(f)%a, j))%name
        end do
        h = h//')'
        if (nodes(f)%b /= 0) h = h//' result('//nodes(nodes(f)%b)%name//')'
        if (give) then
            rname = fresh_name(nodes(f)%name//'_res')
            h = h//' result('//rname//')'
            res_name = nodes(f)%name
            if (len(tp) > 0) res_decl = tp//' :: '//nodes(f)%name
            res_map = res_map//int_str(int(f, kind=i8))//'='//rname//'|'
        end if
        head_need = use_need
        use_need = saved_need
        cur_u = saved_u
        call comments_before(nodes(f)%line)
        at = len(out)
        call put(h)
        if (allocated(make_simple)) then
            if (f <= size(make_simple)) then
                if (make_simple(f)) out = out(1:len(out) - 1)//'  ! could be simple'//achar(10)
            end if
        end if
        call trailing_comment(nodes(f)%line, at)
        body_at = len(out)
        depth = depth + 1
        mark = nval
        call find_value_arrays(f)
        call emit_body(f)
        nval = mark
        call comments_before(nodes(f)%end_line)
        ! (Its name, as the result, now the RESULT's.)
        if (give) out = out(1:body_at)//word_renamed(out(body_at + 1:), nodes(f)%name, rname)
        call intrinsic_clashes(f, at)
        res_name = host_res
        res_decl = host_decl
        depth = depth - 1
        call put('end '//what//' '//nodes(f)%name)
    end subroutine emit_procedure

    !> Whether the source of procedure f has nm as a keyword argument, as
    !> "(nm =" or ", nm =" (then a RESULT is not given: the renaming of its
    !> name in the text would take it for the result).
    logical function kwarg_named(f, nm) result(yes)
        integer, value :: f
        character(*), intent(in) :: nm
        integer :: p, q, e, b
        yes = .false.
        if (.not. allocated(lower_src)) lower_src = lower(src_text)
        if (nodes(f)%line < 1 .or. nodes(f)%end_line > nlines) return
        b = line_start(nodes(f)%line)
        e = line_start(nodes(f)%end_line + 1) - 1
        p = b
        do
            q = index(lower_src(p:e), nm)
            if (q == 0) return
            q = p + q - 1
            p = q + 1
            if (q > 1) then
                if (name_char(lower_src(q - 1:q - 1))) cycle
            end if
            ! (After it, "=" but not "==".)
            b = q + len(nm)
            do while (b <= e)
                if (lower_src(b:b) /= ' ') exit
                b = b + 1
            end do
            if (b >= e) cycle
            if (lower_src(b:b) /= '=' .or. lower_src(b + 1:b + 1) == '=') cycle
            ! (Before it, "(" or ",".)
            b = q - 1
            do while (b >= 1)
                if (lower_src(b:b) /= ' ') exit
                b = b - 1
            end do
            if (b < 1) cycle
            if (lower_src(b:b) == '(' .or. lower_src(b:b) == ',') then
                if (.not. in_comment(q)) then
                    yes = .true.
                    return
                end if
            end if
        end do
    end function kwarg_named

    !> Whether position x of the source is in a comment: after a "!" on
    !> its line, or on a fixed-form comment line ("C" or "*" in column
    !> 1, not followed by a letter).
    logical function in_comment(x)
        integer, intent(in) :: x
        integer :: l0
        l0 = index(lower_src(1:x), achar(10), back=.true.) + 1
        in_comment = index(lower_src(l0:x), '!') > 0
        if (in_comment .or. l0 >= x) return
        if (lower_src(l0:l0) == '*') in_comment = .true.
        if (lower_src(l0:l0) == 'c') in_comment = .not. name_start(lower_src(l0 + 1:l0 + 1))
    end function in_comment

    !> Name nm, or nm2, nm3, ... if the source has nm as a word (but in a
    !> comment).
    function fresh_name(nm) result(r)
        character(*), intent(in) :: nm
        character(:), allocatable :: r
        integer :: k
        if (.not. allocated(lower_src)) lower_src = lower(src_text)
        r = nm
        k = 1
        do while (has_word(lower_src, r))
            k = k + 1
            r = nm//int_str(int(k, kind=i8))
        end do
    contains
        logical function has_word(t, w)
            character(*), intent(in) :: t, w
            integer :: p, q
            has_word = .false.
            p = 1
            do
                q = index(t(p:), w)
                if (q == 0) return
                q = p + q - 1
                has_word = .true.
                if (q > 1) then
                    if (name_char(t(q - 1:q - 1))) has_word = .false.
                end if
                if (q + len(w) <= len(t)) then
                    if (name_char(t(q + len(w):q + len(w)))) has_word = .false.
                end if
                if (has_word) has_word = .not. in_comment(q)
                if (has_word) return
                p = q + 1
            end do
        end function has_word
    end function fresh_name

    !> Text t with name a, as a word of the code (not of a comment or a
    !> character literal, nor a component, x%a), written b.
    function word_renamed(t, a, b) result(r)
        character(*), intent(in) :: t, a, b
        character(:), allocatable :: r
        integer :: p, q
        character :: c
        r = ''
        p = 1
        do while (p <= len(t))
            c = t(p:p)
            if (c == '!') then
                q = index(t(p:), achar(10))
                if (q == 0) q = len(t) - p + 1
                r = r//t(p:p + q - 1)
                p = p + q
            else if (c == '''' .or. c == '"') then
                q = index(t(p + 1:), c)
                if (q == 0) q = len(t) - p
                r = r//t(p:p + q)
                p = p + q + 1
            else if (name_start(c)) then
                q = p
                do while (q < len(t))
                    if (.not. name_char(t(q + 1:q + 1))) exit
                    q = q + 1
                end do
                if (t(p:q) == a .and. .not. (p > 1 .and. t(max(p - 1, 1):max(p - 1, 1)) == '%')) then
                    r = r//b
                else
                    r = r//t(p:q)
                end if
                p = q + 1
            else if (c >= '0' .and. c <= '9') then
                ! (A number, with its exponent or kind: 1.5e3_dp.)
                q = p
                do while (q < len(t))
                    if (.not. name_char(t(q + 1:q + 1)) .and. t(q + 1:q + 1) /= '.') exit
                    q = q + 1
                end do
                r = r//t(p:q)
                p = q + 1
            else
                r = r//c
                p = p + 1
            end if
        end do
    end function word_renamed

    !> The variables and named constants unit u (written in out after
    !> position at, its body at depth) declares that have the name of an
    !> intrinsic function, which they hide there: reported, or with
    !> rename_intrinsics renamed name_ in its text. Not a type keyword (REAL,
    !> KIND), a name in an EXTERNAL, INTRINSIC or NAMELIST statement, one
    !> written "name=" inside parentheses (a keyword argument or specifier
    !> to which it may be), nor a library's dummy (its interface).
    subroutine intrinsic_clashes(u, at)
        integer, value :: u, at
        character(:), allocatable :: t, ind, ln, nm, done, nw, ents
        integer :: p, q, z, j
        logical :: skip
        if (at < 0 .or. at >= len(out)) return
        t = out(at + 1:)
        ind = repeat(' ', 4*min(depth, 10))
        done = '|'
        p = 1
        do while (p <= len(t))
            q = index(t(p:), achar(10))
            if (q == 0) q = len(t) - p + 2
            ln = t(p:p + q - 2)
            p = p + q
            if (len(ln) <= len(ind)) cycle
            if (ln(1:len(ind)) /= ind .or. ln(len(ind) + 1:len(ind) + 1) == ' ') cycle
            z = index(ln, ' :: ')
            if (z == 0) cycle
            if (.not. is_decl_spec(ln(len(ind) + 1:z - 1))) cycle
            if (index(ln(1:z), 'external') > 0 .or. index(ln(1:z), 'intrinsic') > 0 .or. &
                index(ln(1:z), 'procedure') > 0 .or. index(ln(1:z), 'public') > 0 .or. &
                index(ln(1:z), 'private') > 0) cycle
            ents = no_comment(ln(z + 4:))
            if (len(ents) > 0) then
                if (ents(len(ents):len(ents)) == '&') ents = ents(1:len(ents) - 1)
            end if
            nw = decl_names(ents)
            do while (len(nw) > 0)
                j = index(nw, '|')
                nm = nw(1:j - 1)
                nw = nw(j + 1:)
                if (index(done, '|'//nm//'|') > 0) cycle
                done = done//nm//'|'
                if (index(STANDARD_FUNCTIONS, ' '//nm//' ') == 0) cycle
                select case (nm)
                case ('real', 'logical', 'complex', 'character', 'kind', 'len', 'int')
                    cycle
                end select
                if (nm == nodes(u)%name) cycle
                skip = kwarg_named(u, nm) .or. in_attr_stmt(t, nm) .or. keyword_like(t, nm)
                if (.not. skip .and. keep_unused .and. nodes(u)%a /= 0) then
                    do j = 1, nkids(nodes(u)%a)
                        if (nodes(kid(nodes(u)%a, j))%name == nm) skip = .true.
                    end do
                end if
                if (skip .or. .not. rename_intrinsics) then
                    report = report//'intrinsic  '//nm//': a name of '//nodes(u)%name// &
                             ' that hides the intrinsic function'
                    if (rename_intrinsics) report = report//' (not renamed)'
                    report = report//achar(10)
                    cycle
                end if
                t = word_renamed(t, nm, fresh_name(nm//'_'))
                report = report//'renamed    '//nm//': in '//nodes(u)%name//', as '//fresh_name(nm//'_')// &
                         achar(10)
            end do
        end do
        out = out(1:at)//t
    contains
        !> Whether nm is in an EXTERNAL, INTRINSIC or NAMELIST statement of
        !> text x.
        logical function in_attr_stmt(x, nm)
            character(*), intent(in) :: x, nm
            integer :: a, b
            character(:), allocatable :: l1
            in_attr_stmt = .false.
            a = 1
            do while (a <= len(x))
                b = index(x(a:), achar(10))
                if (b == 0) b = len(x) - a + 2
                l1 = adjustl(x(a:a + b - 2))
                a = a + b
                if (index(l1, 'external') == 0 .and. index(l1, 'intrinsic') == 0 .and. index(l1, 'namelist') /= 1) &
                    cycle
                if (index(l1, 'external') > 0 .and. index(l1, '::') == 0 .and. index(l1, 'external') /= 1) cycle
                if (names_any(l1, '|'//nm//'|')) in_attr_stmt = .true.
            end do
        end function in_attr_stmt
        !> Whether text x has "nm =" (not "==") inside parentheses.
        logical function keyword_like(x, nm)
            character(*), intent(in) :: x, nm
            integer :: a, b, lv
            keyword_like = .false.
            lv = 0
            a = 1
            do while (a <= len(x))
                select case (x(a:a))
                case ('(')
                    lv = lv + 1
                case (')')
                    lv = max(lv - 1, 0)
                case (achar(10))
                    lv = 0
                case ('''', '"')
                    b = index(x(a + 1:), x(a:a))
                    if (b == 0) return
                    a = a + b
                case default
                    if (lv > 0 .and. x(a:a) == nm(1:1)) then
                        if (a + len(nm) - 1 <= len(x)) then
                            if (x(a:a + len(nm) - 1) == nm) then
                                b = a + len(nm)
                                if (.not. (a > 1 .and. name_char(x(max(a - 1, 1):max(a - 1, 1))))) then
                                    do while (b <= len(x))
                                        if (x(b:b) /= ' ') exit
                                        b = b + 1
                                    end do
                                    if (b < len(x)) then
                                        if (x(b:b) == '=' .and. x(b + 1:b + 1) /= '=') then
                                            keyword_like = .true.
                                            return
                                        end if
                                    end if
                                end if
                            end if
                        end if
                    end if
                end select
                a = a + 1
            end do
        end function keyword_like
    end subroutine intrinsic_clashes

    !> The name of the RESULT the backend gave function u ('' if none).
    function added_result(u) result(r)
        integer, value :: u
        character(:), allocatable :: r
        integer :: p, q
        r = ''
        if (.not. allocated(res_map)) return
        p = index(res_map, '|'//int_str(int(u, kind=i8))//'=')
        if (p == 0) return
        p = p + len(int_str(int(u, kind=i8))) + 2
        q = index(res_map(p:), '|')
        r = res_map(p:p + q - 2)
    end function added_result

    !> The statements of a unit, then its internal procedures. USE statements
    !> come first (with those of the unit's enumeration types); the copies of
    !> VALUE arrays are made where the executable part starts.
    recursive subroutine emit_body(u)
        integer, value :: u
        integer :: j, c, k, use_at, host_u, last, e
        character(:), allocatable :: host_need, host_seen
        logical :: started, res_put, implicit_put, has_contains
        type(dinit_t), allocatable :: host_dinits(:)
        integer, allocatable :: host_dsets(:), sfs(:)
        integer :: sf_from
        character(:), allocatable :: sf_drop
        ! (An internal procedure's are its own; its host's USE serves it.)
        host_u = cur_u
        host_need = '|'
        if (allocated(use_need)) host_need = use_need
        if (.not. allocated(use_seen)) use_seen = '|'
        host_seen = use_seen
        cur_u = u
        use_need = '|'
        ! (What its prefix needs, emit_procedure.)
        if (allocated(head_need)) then
            use_need = head_need
            deallocate (head_need)
        end if
        if (allocated(dinits)) call move_alloc(dinits, host_dinits)
        if (allocated(dsets)) call move_alloc(dsets, host_dsets)
        call find_data_inits(u, .true.)
        call init_constants(u)
        call lead_constants(u)
        if (nodes(u)%kind == N_FUNCTION) call save_inits(u)
        call find_aliases(u)
        sf_from = len(out)
        call emit_uses(u, use_at)
        call plan_stmt_fns(u, sfs, sf_drop)
        sf_drop = sf_drop//gnu_decls(u)
        has_contains = .false.
        started = .false.
        last = nkids(u)
        if (last > 0) then
            if (nodes(kid(u, last))%kind == N_CONTAINS) last = last - 1
        end if
        j = 0
        res_put = .false.
        implicit_put = .false.
        do while (j < nkids(u))
            j = j + 1
            c = kid(u, j)
            if (nodes(c)%kind == N_USE) cycle
            ! (A statement function: an internal function now.)
            if (any(sfs == c)) cycle
            ! (After its IMPLICIT statements: where its declarations start,
            ! and the declaration of a function's result its prefix typed.)
            if (nodes(c)%kind == N_IMPLICIT_NONE) then
                implicit_put = .true.
            else if (.not. res_put) then
                res_put = .true.
                call put_result_decl()
            end if
            if (.not. started .and. .not. is_spec(c)) then
                call pm_uses(u, .true.)
                call put_proc_dummies(u)
                call put_externals(u)
                call declare_hoists(u)
                call drop_entities(sf_from, sf_drop)
                call order_spec(u)
                call start_execution()
                started = .true.
            end if
            ! (After the statement functions, which belong to the
            ! specification part.)
            if (started .and. .not. aliases_open .and. size(alias_name) > 0 .and. .not. stmt_fn_def(c) .and. &
                nodes(c)%kind /= N_CONTAINS) call open_aliases()
            if (started .and. j <= last .and. .not. keep_goto) then
                ! (GO TOs restructured: e, the last statement written.)
                e = try_goto_patterns(u, j, last)
                if (e > 0) then
                    j = e
                    cycle
                end if
            end if
            ! (A RETURN just before END, which nothing branches to: END
            ! returns.)
            if (j == last .and. nodes(c)%kind == N_RETURN .and. &
                (nodes(u)%kind == N_FUNCTION .or. nodes(u)%kind == N_PROGRAM)) then
                if (.not. labelled(c)) then
                    call comments_before(nodes(c)%line)
                    cycle
                end if
            end if
            if (started .and. j <= last) then
                e = element_run(u, j, last)
                if (e == 0) e = stmt_run(u, j, last)
                if (e > 0) then
                    j = e
                    cycle
                end if
            end if
            if (nodes(c)%kind == N_CONTAINS) then
                has_contains = .true.
                call close_aliases()
                depth = depth - 1
                call put('contains')
                depth = depth + 1
                call add_uses(use_at)
                call put_stmt_fns(u, sfs)
                if (nodes(u)%kind /= N_MODULE) internal_depth = internal_depth + 1
                do k = 1, nkids(c)
                    call put_blank()
                    call emit_procedure(kid(c, k))
                end do
                if (nodes(u)%kind /= N_MODULE) internal_depth = internal_depth - 1
            else
                call emit_stmt(c)
            end if
        end do
        if (.not. res_put) call put_result_decl()
        if (.not. started) then
            call pm_uses(u, .true.)
            call put_proc_dummies(u)
            call put_externals(u)
            call declare_hoists(u)
            call drop_entities(sf_from, sf_drop)
            call order_spec(u)
            call start_execution()
        end if
        if (size(sfs) > 0 .and. .not. has_contains) then
            call close_aliases()
            call comments_before(nodes(u)%end_line)
            depth = depth - 1
            call put('contains')
            depth = depth + 1
            call put_stmt_fns(u, sfs)
        end if
        call close_aliases()
        call add_uses(use_at)
        cur_u = host_u
        use_need = host_need
        use_seen = host_seen
        deallocate (dinits, dsets)
        if (allocated(host_dinits)) call move_alloc(host_dinits, dinits)
        if (allocated(host_dsets)) call move_alloc(host_dsets, dsets)
    contains
        subroutine put_result_decl()
            if (implicit_put) spec_from = len(out)
            if (.not. allocated(res_decl)) return
            if (len(res_decl) > 0) call put(res_decl)
            res_decl = ''
        end subroutine put_result_decl
    end subroutine emit_body

    !> The statement functions of unit u that become internal functions
    !> (sfs: their definitions), and the names its declarations lose (drop,
    !> '|f|x|'): the functions', and their dummies' that u names nowhere
    !> else. None where keep_stmt_fns, in an internal procedure, or where
    !> a type is not known.
    subroutine plan_stmt_fns(u, sfs, drop)
        integer, value :: u
        integer, allocatable, intent(out) :: sfs(:)
        character(:), allocatable, intent(out) :: drop
        integer :: j, c, k, lhs
        type(tinfo_t) :: t
        character(:), allocatable :: elsewhere, dums
        allocate (sfs(0))
        drop = '|'
        if (keep_stmt_fns .or. internal_depth > 0) return
        if (nodes(u)%kind /= N_FUNCTION .and. nodes(u)%kind /= N_PROGRAM) return
        dums = '|'
        do j = 1, nkids(u)
            c = kid(u, j)
            if (.not. stmt_fn_def(c)) cycle
            lhs = nodes(c)%a
            t = name_tinfo(u, nodes(lhs)%name)
            if (.not. plain_type(t)) then
                deallocate (sfs)
                allocate (sfs(0))
                drop = '|'
                return
            end if
            do k = 1, nkids(lhs)
                t = name_tinfo(u, nodes(kid(lhs, k))%name)
                if (.not. plain_type(t)) then
                    deallocate (sfs)
                    allocate (sfs(0))
                    drop = '|'
                    return
                end if
                dums = dums//nodes(kid(lhs, k))%name//'|'
            end do
            sfs = [sfs, c]
            drop = drop//nodes(lhs)%name//'|'
        end do
        if (size(sfs) == 0) return
        ! (A dummy's name that is also a variable of u stays declared.)
        elsewhere = '|'
        do j = 1, nkids(u)
            c = kid(u, j)
            if (any(sfs == c)) cycle
            call names_in(c, .false.)
        end do
        if (nodes(u)%a > 0) call names_in(nodes(u)%a, .false.)
        k = 2
        do while (k <= len(dums))
            j = index(dums(k:), '|') + k - 1
            if (index(elsewhere, '|'//dums(k:j - 1)//'|') == 0 .and. index(drop, '|'//dums(k:j - 1)//'|') == 0) &
                drop = drop//dums(k:j - 1)//'|'
            k = j + 1
        end do
    contains
        logical function plain_type(t)
            type(tinfo_t), intent(in) :: t
            plain_type = t%ty == TT_INT .or. t%ty == TT_REAL .or. t%ty == TT_COMPLEX .or. t%ty == TT_LOGICAL
            if (plain_type) plain_type = t%rank == 0
        end function plain_type
        !> The names the tree of n refers to (not those a declaration gives).
        recursive subroutine names_in(n, decl)
            integer, value :: n
            logical, value :: decl
            integer :: q
            if (n <= 0) return
            if ((nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL) .and. .not. decl) then
                if (len(nodes(n)%name) > 0) elsewhere = elsewhere//nodes(n)%name//'|'
            end if
            if (nodes(n)%kind == N_DECL) then
                call names_in(nodes(n)%a, .false.)
                call names_in(nodes(n)%b, .false.)
                do q = 1, nkids(n)
                    call names_in(nodes(kid(n, q))%a, .false.)
                    call names_in(nodes(kid(n, q))%b, .false.)
                end do
                return
            end if
            call names_in(nodes(n)%a, .false.)
            call names_in(nodes(n)%b, .false.)
            if (nodes(n)%kind /= N_FUNCTION) call names_in(nodes(n)%c, .false.)
            call names_in(nodes(n)%d, .false.)
            do q = 1, nkids(n)
                if (nodes(n)%kind == N_CONTAINS) cycle
                call names_in(kid(n, q), .false.)
            end do
        end subroutine names_in
    end subroutine plan_stmt_fns

    !> The names of gfortran's functions (IARGC, LGAMMA) that unit u gives a
    !> type, "INTEGER IARGC", and references only as those functions, now
    !> their standard equivalents: their declarations go ('|iargc|').
    function gnu_decls(u) result(r)
        integer, value :: u
        character(:), allocatable :: r, seen
        integer :: j, d, e
        r = ''
        seen = '|'
        do j = 1, nkids(u)
            d = kid(u, j)
            if (nodes(d)%kind /= N_DECL) cycle
            if (iand(nodes(d)%ival, int(DECL_EXTERNAL + DECL_PARAMETER, kind=i8)) /= 0) cycle
            do e = 1, nkids(d)
                if (.not. gnu_function(nodes(kid(d, e))%name)) cycle
                if (nodes(kid(d, e))%a /= 0 .or. nodes(kid(d, e))%b /= 0 .or. nodes(d)%b /= 0) cycle
                seen = seen//nodes(kid(d, e))%name//'|'
            end do
        end do
        if (len(seen) == 1) return
        do j = 1, nkids(u)
            d = kid(u, j)
            if (nodes(d)%kind == N_DECL) cycle
            call unseen(d)
        end do
        if (len(seen) > 1) r = seen(2:)
    contains
        !> seen without the names the tree of n refers to.
        recursive subroutine unseen(n)
            integer, value :: n
            integer :: q, p
            if (n <= 0) return
            if (nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL) then
                p = index(seen, '|'//nodes(n)%name//'|')
                if (p > 0 .and. len(nodes(n)%name) > 0) seen = seen(1:p)//seen(p + len(nodes(n)%name) + 2:)
            end if
            call unseen(nodes(n)%a)
            call unseen(nodes(n)%b)
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) call unseen(nodes(n)%c)
            call unseen(nodes(n)%d)
            do q = 1, nkids(n)
                call unseen(kid(n, q))
            end do
        end subroutine unseen
    end function gnu_decls

    !> The statement functions sfs of unit u as internal functions: PURE
    !> unless one calls a procedure (not intrinsic) and u is not pure, or
    !> calls a statement function that is not; the dummies INTENT(IN).
    subroutine put_stmt_fns(u, sfs)
        integer, value :: u
        integer, intent(in) :: sfs(:)
        integer :: j, k, lhs, st
        character(:), allocatable :: h, rn, impure_fns
        type(tinfo_t) :: t
        logical :: host_pure, pure_fn
        host_pure = iand(nodes(u)%ival, int(FN_PURE + FN_ELEMENTAL, kind=i8)) /= 0 .and. &
                    iand(nodes(u)%ival, int(FN_IMPURE, kind=i8)) == 0
        if (allocated(make_pure)) then
            if (u <= size(make_pure)) host_pure = host_pure .or. make_pure(u)
        end if
        impure_fns = '|'
        do j = 1, size(sfs)
            st = sfs(j)
            lhs = nodes(st)%a
            pure_fn = host_pure .or. .not. calls_procedure(nodes(st)%b)
            if (pure_fn) pure_fn = .not. calls_impure_sf(nodes(st)%b)
            if (.not. pure_fn) impure_fns = impure_fns//nodes(lhs)%name//'|'
            call put_blank()
            call comments_before(nodes(st)%line)
            h = merge('pure function ', 'function      ', pure_fn)
            h = trim(h)//' '//nodes(lhs)%name//'('
            do k = 1, nkids(lhs)
                if (k > 1) h = h//', '
                h = h//nodes(kid(lhs, k))%name
            end do
            h = h//')'
            rn = nodes(lhs)%name
            if (.not. keep_results) then
                rn = fresh_name(nodes(lhs)%name//'_res')
                h = h//' result('//rn//')'
            end if
            call put(h)
            depth = depth + 1
            do k = 1, nkids(lhs)
                t = name_tinfo(u, nodes(kid(lhs, k))%name)
                call put(type_text(t)//', intent(in) :: '//nodes(kid(lhs, k))%name)
            end do
            call run_reset()
            t = name_tinfo(u, nodes(lhs)%name)
            call put(type_text(t)//' :: '//rn)
            call put(rn//' = '//expr_text(nodes(st)%b))
            depth = depth - 1
            call put('end function '//nodes(lhs)%name)
        end do
    contains
        !> Whether expression e references a procedure that is not intrinsic
        !> nor a statement function.
        recursive logical function calls_procedure(e) result(yes)
            integer, value :: e
            integer :: q
            yes = .false.
            if (e <= 0) return
            if (nodes(e)%kind == N_CALL) then
                if (callee_of(e) == CALLEE_PROC) then
                    yes = .true.
                    return
                end if
            end if
            yes = calls_procedure(nodes(e)%a) .or. calls_procedure(nodes(e)%b)
            if (yes) return
            do q = 1, nkids(e)
                if (calls_procedure(kid(e, q))) then
                    yes = .true.
                    return
                end if
            end do
        end function calls_procedure
        !> Whether e references a statement function written impure.
        recursive logical function calls_impure_sf(e) result(yes)
            integer, value :: e
            integer :: q
            yes = .false.
            if (e <= 0) return
            if (nodes(e)%kind == N_CALL) then
                if (index(impure_fns, '|'//nodes(e)%name//'|') > 0) then
                    yes = .true.
                    return
                end if
            end if
            yes = calls_impure_sf(nodes(e)%a) .or. calls_impure_sf(nodes(e)%b)
            if (yes) return
            do q = 1, nkids(e)
                if (calls_impure_sf(kid(e, q))) then
                    yes = .true.
                    return
                end if
            end do
        end function calls_impure_sf
    end subroutine put_stmt_fns

    !> The entities named in names ('|f|x|') left out of the declarations
    !> written in out after position from; a declaration left with none
    !> goes, a continued one is written anew. (Not one with a comment.)
    subroutine drop_entities(from, names)
        integer, value :: from
        character(*), intent(in) :: names
        character(:), allocatable :: t, r, ln, ents, kept, one, nm, phys, nx
        integer :: p, q, z, i, lv, b, save_depth
        character :: qc
        logical :: cont
        if (len(names) <= 1) return
        if (from < 0 .or. from >= len(out)) return
        t = out(from + 1:)
        r = ''
        p = 1
        do while (p <= len(t))
            q = index(t(p:), achar(10))
            if (q == 0) q = len(t) - p + 2
            ln = t(p:p + q - 2)
            p = p + q
            phys = ln//achar(10)
            ! (A continued declaration, as one line.)
            cont = .false.
            do while (len_trim(ln) > 0 .and. index(ln, '!') == 0)
                if (ln(len_trim(ln):len_trim(ln)) /= '&' .or. p > len(t)) exit
                q = index(t(p:), achar(10))
                if (q == 0) q = len(t) - p + 2
                nx = adjustl(t(p:p + q - 2))
                phys = phys//t(p:p + q - 1)
                p = p + q
                if (len(nx) > 0) then
                    if (nx(1:1) == '&') nx = nx(2:)
                end if
                ln = ln(1:len_trim(ln) - 1)//nx
                cont = .true.
            end do
            z = index(ln, ' :: ')
            if (z > 0 .and. index(ln, '!') == 0 .and. index(ln, '&') == 0) then
                if (is_decl_spec(adjustl(ln(1:z - 1))) .and. index(ln(1:z), 'parameter') == 0) then
                    ents = ln(z + 4:)
                    kept = ''
                    lv = 0
                    qc = ' '
                    b = 1
                    do i = 1, len(ents) + 1
                        if (i <= len(ents)) then
                            if (qc /= ' ') then
                                if (ents(i:i) == qc) qc = ' '
                                cycle
                            end if
                            select case (ents(i:i))
                            case ('''', '"')
                                qc = ents(i:i)
                                cycle
                            case ('(', '[')
                                lv = lv + 1
                                cycle
                            case (')', ']')
                                lv = lv - 1
                                cycle
                            case (',')
                                if (lv > 0) cycle
                            case default
                                cycle
                            end select
                        end if
                        one = trim(adjustl(ents(b:i - 1)))
                        b = i + 1
                        nm = one
                        if (scan(nm, '(=* ') > 0) nm = nm(1:scan(nm, '(=* ') - 1)
                        if (index(names, '|'//nm//'|') > 0) cycle
                        if (len(kept) > 0) kept = kept//', '
                        kept = kept//one
                    end do
                    if (len(kept) == 0) cycle
                    if (kept /= ents) then
                        ln = ln(1:z + 3)//kept
                        if (cont .or. len(ln) > WRAP) then
                            ! (Split again as put splits.)
                            out = out(1:from)//r
                            save_depth = depth
                            depth = (verify(ln, ' ') - 1)/4
                            call run_reset()
                            call put(trim(adjustl(ln)))
                            call run_reset()
                            depth = save_depth
                            r = out(from + 1:)
                            cycle
                        end if
                        r = r//ln//achar(10)
                        cycle
                    end if
                end if
            end if
            r = r//phys
        end do
        out = out(1:from)//r
    end subroutine drop_entities

    !> The USEs of the module entities what the unit's statements need
    !> (use_need), one per module, put where its USE statements end (at, a
    !> position in out), once its statements are written.
    subroutine add_uses(at)
        integer, intent(in) :: at
        character(:), allocatable :: rest, entry, mods, lines, md, names
        integer :: i, c
        if (len(use_need) <= 1) return
        ! (The modules, in the order first needed.)
        mods = '|'
        rest = use_need(2:)
        do
            i = index(rest, '|')
            if (i == 0) exit
            entry = rest(1:i - 1)
            rest = rest(i + 1:)
            c = index(entry, ':')
            if (index(mods, '|'//entry(1:c - 1)//'|') == 0) mods = mods//entry(1:c - 1)//'|'
        end do
        lines = ''
        rest = mods(2:)
        do
            i = index(rest, '|')
            if (i == 0) exit
            md = rest(1:i - 1)
            rest = rest(i + 1:)
            names = module_names(md)
            if (md == 'iso_fortran_env') then
                lines = lines//repeat(' ', 4*min(depth, 10))//'use, intrinsic :: iso_fortran_env, only: '// &
                        names//achar(10)
            else
                lines = lines//repeat(' ', 4*min(depth, 10))//'use '//md//', only: '//names//achar(10)
            end if
        end do
        out = out(1:at)//lines//out(at + 1:)
        use_seen = use_seen//use_need(2:)
        use_need = '|'
    contains
        !> The names use_need has of module m, separated by commas.
        function module_names(m) result(s)
            character(*), intent(in) :: m
            character(:), allocatable :: s, r, x
            integer :: j
            s = ''
            r = use_need(2:)
            do
                j = index(r, '|')
                if (j == 0) exit
                x = r(1:j - 1)
                r = r(j + 1:)
                if (x(1:index(x, ':') - 1) /= m) cycle
                if (len(s) > 0) s = s//', '
                s = s//x(index(x, ':') + 1:)
            end do
        end function module_names
    end subroutine add_uses

    logical function is_spec(st)
        integer, value :: st
        select case (nodes(st)%kind)
        case (N_USE, N_IMPLICIT_NONE, N_DECL, N_TYPEDEF, N_ACCESS, N_INTERFACE, N_ENUM_TYPE, N_DATA, N_NAMELIST, &
              N_EQUIV, N_COMMON, N_ATTR)
            is_spec = .true.
        case default
            is_spec = .false.
        end select
    end function is_spec

    !> The unit's USE statements, then the modules of its enumeration types;
    !> at, where they end in out.
    subroutine emit_uses(u, at)
        integer, value :: u
        integer, intent(out) :: at
        integer :: j
        do j = 1, nkids(u)
            if (nodes(kid(u, j))%kind == N_USE) call emit_stmt(kid(u, j))
        end do
        do j = 1, nenum
            if (enum_host(j) /= u) cycle
            call put('use '//enum_mod(j)%s)
            if (.not. allocated(use_seen)) use_seen = '|'
            use_seen = use_seen//enum_mod(j)%s//':*|'
        end do
        if (helper_calls(u)) call put('use sfort_f2023, only: sfort_tokenize')
        call pm_uses(u, .false.)
        call emit_common_uses(u)
        at = len(out)
        call emit_implicit(u)
    end subroutine emit_uses

    !> IMPLICIT NONE (in a program, external procedure or module) where
    !> implicit typing applied or none did, and declarations of the names
    !> it typed.
    subroutine emit_implicit(u)
        integer, value :: u
        type(why_t), allocatable :: lines(:)
        character(:), allocatable :: need, done
        integer :: j, i
        ext_written = '|'
        ! (Also where sfort had IMPLICIT NONE without the statement: in
        ! free form, unless --implicit-typing.)
        if ((implicit_none_for(u) .or. implicit_none_unstated(u)) .and. u /= pm_member) call put(inone(u))
        ! (The comments before its first declaration, which describe the
        ! unit, before the declarations of what was typed implicitly;
        ! spec_from, where its declarations start, for order_spec.)
        do j = 1, nkids(u)
            i = kid(u, j)
            if (nodes(i)%kind == N_USE .or. nodes(i)%kind == N_IMPLICIT_NONE) cycle
            if (is_spec(i)) call comments_before(nodes(i)%line)
            exit
        end do
        spec_from = len(out)
        need = '|'
        call implicit_declarations(u, lines, need)
        done = ''
        do j = 1, size(lines)
            call put_implicit_line(lines(j)%s, done)
        end do
        ! (Each ISO_FORTRAN_ENV name those written use.)
        need = need(2:)
        do
            i = index(need, '|')
            if (i == 0) exit
            if (index(done, local_of(need(1:i - 1))) > 0) call need_iso(need(1:i - 1))
            need = need(i + 1:)
        end do
    contains
        !> The local name of entry x of need ("module:local => name").
        function local_of(x) result(r)
            character(*), intent(in) :: x
            character(:), allocatable :: r
            integer :: c
            r = x(index(x, ':') + 1:)
            c = index(r, ' =>')
            if (c > 0) r = r(1:c - 1)
        end function local_of
    end subroutine emit_implicit

    !> A declaration of names typed implicitly, "type :: a, b, ...": those
    !> DATA initializes on lines of their own with their values.
    subroutine put_implicit_line(line, done)
        character(*), intent(in) :: line
        !> The declarations written, appended (their types say the kinds).
        character(:), allocatable, intent(inout) :: done
        character(:), allocatable :: spec, rest, nm, kept
        !> The dummies with an inferred INTENT: IN, OUT, INOUT.
        type(str_t) :: by(3)
        integer :: p, c, q, k
        character(len=*), parameter :: intents(3) = [', intent(in)   ', ', intent(out)  ', ', intent(inout)']
        p = index(line, ' :: ')
        if (p > 0 .and. allocated(ext_written)) then
            if (index(line(1:p), 'external') > 0) ext_written = ext_written//replace_all(line(p + 4:), ', ', '|')//'|'
        end if
        if (p == 0) then
            call put(line)
            done = done//line//achar(10)
            return
        end if
        spec = line(1:p - 1)
        rest = line(p + 4:)
        kept = ''
        do
            c = index(rest, ', ')
            if (c == 0) then
                nm = rest
            else
                nm = rest(1:c - 1)
            end if
            q = dinit_of(0, nm)
            if (is_alias(nm) .or. common_object(cur_u, nm) .or. pm_ref(cur_u, nm)) then
                ! (Nor a procedure of the module of external procedures.)
                continue
            else if (dummy_of(nm)) then
                k = inferred_intent(nm)
                if (k /= 0) then
                    ! (Dummies with an inferred INTENT: a line for each.)
                    if (.not. allocated(by(k)%s)) then
                        by(k)%s = nm
                    else
                        by(k)%s = by(k)%s//', '//nm
                    end if
                else
                    if (len(kept) > 0) kept = kept//', '
                    kept = kept//nm
                end if
            else if (q > 0) then
                call put(initialized(spec//' :: '//nm, q))
                done = done//spec//achar(10)
            else
                if (len(kept) > 0) kept = kept//', '
                kept = kept//nm
            end if
            if (c == 0) exit
            rest = rest(c + 2:)
        end do
        do k = 1, 3
            if (.not. allocated(by(k)%s)) cycle
            call put(spec//trim(intents(k))//' :: '//by(k)%s)
            done = done//spec//achar(10)
        end do
        if (len(kept) > 0) then
            call put(spec//' :: '//kept)
            done = done//spec//achar(10)
        end if
    end subroutine put_implicit_line

    !> The DATA initialization of name, declared by st (0: typed implicitly),
    !> as an index of dinits, or 0.
    integer function dinit_of(st, name) result(q)
        integer, value :: st
        character(*), intent(in) :: name
        if (allocated(dinits)) then
            do q = 1, size(dinits)
                if (dinits(q)%decl == st .and. dinits(q)%name == name) return
            end do
        end if
        q = 0
    end function dinit_of

    !> Declaration s of one entity with the value of dinits(q): PARAMETER
    !> (not SAVE) for a named constant, and " = value" (none for a variable
    !> whose declaration has its value, init_constants).
    function initialized(s, q) result(r)
        character(*), intent(in) :: s
        integer, value :: q
        character(:), allocatable :: r
        integer :: p
        p = index(s, ' :: ')
        r = s(1:p - 1)
        if (dinits(q)%param) then
            p = index(r, ', save')
            if (p > 0) r = r(1:p - 1)//r(p + 6:)
            r = r//', parameter'
        else if (dinits(q)%save .and. index(r, ', save') == 0) then
            r = r//', save'
        end if
        r = r//s(index(s, ' :: '):)
        if (len(dinits(q)%init) > 0) r = r//' = '//dinits(q)%init
    end function initialized

    !> The variables of unit u that DATA statements initialize whole and that
    !> can instead have the value as an initializer (dinits), and the DATA
    !> sets that then go (dsets); named constants if consts, where nothing
    !> defines them.
    subroutine find_data_inits(u, consts)
        integer, value :: u
        logical, intent(in) :: consts
        integer :: j, k, st, arm, nobj, q, at, n
        type(str_t), allocatable :: vals(:)
        type(dinit_t), allocatable :: found(:)
        integer, allocatable :: sizes(:), decls(:), ranks(:)
        type(str_t), allocatable :: exts(:)
        logical :: ok
        allocate (dinits(0), dsets(0))
        do j = 1, nkids(u)
            st = kid(u, j)
            if (nodes(st)%kind /= N_DATA) cycle
            do k = 1, nkids(st)
                arm = kid(st, k)
                nobj = nkids(nodes(arm)%a)
                if (nobj == 0) cycle
                allocate (sizes(nobj), decls(nobj), ranks(nobj), exts(nobj))
                ok = expand_values(nodes(arm)%b, vals)
                do q = 1, nobj
                    if (.not. ok) exit
                    ok = whole_candidate(u, kid(nodes(arm)%a, q), decls(q), sizes(q), ranks(q), exts(q)%s)
                end do
                if (ok) ok = sum(sizes) == size(vals)
                if (ok) then
                    allocate (found(nobj))
                    at = 0
                    do q = 1, nobj
                        n = sizes(q)
                        found(q)%name = nodes(kid(nodes(arm)%a, q))%name
                        found(q)%decl = decls(q)
                        if (.not. same_class(vals(at + 1:at + n), ranks(q) > 0)) ok = .false.
                        found(q)%init = init_text(vals(at + 1:at + n), ranks(q), exts(q)%s)
                        found(q)%param = consts
                        if (consts) found(q)%param = .not. stmts_define(u, found(q)%name)
                        at = at + n
                    end do
                    if (ok) then
                        dinits = [dinits, found]
                        dsets = [dsets, arm]
                    end if
                    deallocate (found)
                end if
                deallocate (sizes, decls, ranks, exts)
            end do
        end do
        call element_inits(u, consts)
    end subroutine find_data_inits

    !> The local variables of program or procedure u whose declaration gives
    !> them a value that nothing in u (internal procedures included) may
    !> change, added to dinits as named constants with that value (an empty
    !> init: the declaration's own); without named_constants, only where
    !> folding cannot change a result (fold_risky). Such a variable is SAVE
    !> and keeps its value, so a named constant means the same: a whole variable of
    !> intrinsic type declared once, with no attribute but SAVE and
    !> DIMENSION that a named constant could not have, not named in
    !> COMMON, EQUIVALENCE, NAMELIST or an attribute statement.
    subroutine init_constants(u)
        integer, value :: u
        integer :: j, k, st, e, i, e2
        integer(i8), parameter :: bad = int(DECL_PARAMETER + DECL_ALLOCATABLE + DECL_POINTER + DECL_TARGET + &
                                            DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT + &
                                            DECL_OPTIONAL + DECL_VOLATILE + DECL_EXTERNAL + DECL_PROTECTED + &
                                            DECL_VALUE + DECL_CLASS + DECL_BIND + DECL_LEN_STAR + &
                                            DECL_LEN_COLON + DECL_KIND + DECL_LEN + DECL_CONTIGUOUS, kind=i8)
        character(:), allocatable :: x
        type(dinit_t) :: f
        logical :: ok
        do j = 1, nkids(u)
            st = kid(u, j)
            if (nodes(st)%kind /= N_DECL) cycle
            if (iand(nodes(st)%ival, bad) /= 0) cycle
            select case (nodes(st)%op)
            case (BASE_DERIVED, BASE_PROCEDURE, BASE_TYPEOF, BASE_IMPLICIT)
                cycle
            end select
            do k = 1, nkids(st)
                e = kid(st, k)
                if (nodes(e)%a == 0 .or. nodes(e)%ival == 1 .or. nodes(e)%c /= 0) cycle
                x = nodes(e)%name
                if (dinit_of(st, x) > 0) cycle
                ok = .true.
                do i = 1, nkids(u)
                    select case (nodes(kid(u, i))%kind)
                    case (N_COMMON, N_EQUIV, N_NAMELIST, N_ATTR, N_DATA)
                        if (mentions(kid(u, i), x)) ok = .false.
                    case (N_DECL)
                        ! (Declared once: not also in another declaration.)
                        if (kid(u, i) /= st) then
                            if (any([(nodes(kid(kid(u, i), e2))%name == x, e2=1, nkids(kid(u, i)))])) ok = .false.
                        end if
                    end select
                    if (.not. ok) exit
                end do
                if (.not. ok) cycle
                if (stmts_define(u, x)) cycle
                if (element_passed(u, x)) cycle
                if (.not. named_constants .and. fold_risky(u, x, e)) cycle
                f%name = x
                f%decl = st
                f%init = ''
                f%param = .true.
                dinits = [dinits, f]
            end do
        end do
    end subroutine init_constants

    !> Whether named constant x, which unit u's declaration entity e would
    !> make of a variable, could change what the program computes: gfortran
    !> folds an expression of constants as it compiles, which can differ
    !> from evaluating it at run time. So not where a reference to x that
    !> folds (the whole variable, or an element at constant subscripts) is
    !> in an operand of ** (both operands constant), a divisor or an
    !> argument of an intrinsic other than those that fold exactly (math
    !> functions: MPFR, not the C library; a division by zero or a NaN
    !> refused) that may be constant: one that names no variable of u
    !> (maybe_const). Other arithmetic is rounded alike. Nor an INTEGER of
    !> other than the default kind, whose arithmetic overflows sooner,
    !> refused as it folds where it wraps at run time; nor x initialized
    !> with HUGE or TINY, or with a literal of magnitude above 2**20
    !> (INTEGER), above 1e30 or below 1e-30 (REAL), near the range.
    logical function fold_risky(u, x, e) result(yes)
        integer, value :: u, e
        character(*), intent(in) :: x
        character(*), parameter :: exact = '|size|shape|lbound|ubound|len|len_trim|kind|abs|min|max|maxval|'// &
            'minval|maxloc|minloc|int|nint|floor|ceiling|real|dble|cmplx|aimag|conjg|mod|modulo|sign|dim|'// &
            'trim|adjustl|adjustr|index|scan|verify|char|ichar|achar|iachar|repeat|lge|lgt|lle|llt|any|all|'// &
            'count|merge|reshape|transpose|pack|unpack|spread|cshift|eoshift|logical|present|allocated|'// &
            'associated|huge|tiny|epsilon|digits|precision|range|radix|bit_size|storage_size|iand|ior|ieor|'// &
            'not|ishft|btest|ibset|ibclr|'
        integer :: j
        yes = init_risky(nodes(e)%a)
        if (yes) return
        do j = 1, nkids(u)
            if (nodes(kid(u, j))%kind == N_DECL) cycle
            if (uses_risky(kid(u, j), .false.)) then
                yes = .true.
                return
            end if
        end do
    contains
        !> Whether initializer n has HUGE, TINY or a literal near the range.
        recursive logical function init_risky(n) result(bad)
            integer, value :: n
            integer :: k, ios
            character(:), allocatable :: s
            double precision :: v
            bad = .false.
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_INT, N_REAL)
                s = nodes(n)%name
                if (index(s, '_') > 0) s = s(1:index(s, '_') - 1)
                do k = 1, len(s)
                    if (s(k:k) == 'd' .or. s(k:k) == 'D' .or. s(k:k) == 'q' .or. s(k:k) == 'Q') s(k:k) = 'e'
                end do
                read (s, *, iostat=ios) v
                if (ios /= 0) return
                v = abs(v)
                if (nodes(n)%kind == N_INT) then
                    bad = v > 2.0d0**20
                else
                    bad = v > 1.0d30 .or. (v > 0 .and. v < 1.0d-30)
                end if
                return
            case (N_CALL)
                if (nodes(n)%name == 'huge' .or. nodes(n)%name == 'tiny') then
                    bad = .true.
                    return
                end if
            end select
            bad = init_risky(nodes(n)%a) .or. init_risky(nodes(n)%b)
            if (bad) return
            do k = 1, nkids(n)
                if (init_risky(kid(n, k))) then
                    bad = .true.
                    return
                end if
            end do
        end function init_risky
        !> Whether tree n has a reference to x that folds where risky says
        !> folding could differ, or of a non-default INTEGER kind.
        recursive logical function uses_risky(n, risky) result(bad)
            integer, value :: n
            logical, intent(in) :: risky
            integer :: k, op
            logical :: inner
            bad = .false.
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_NAME, N_CALL)
                if (nodes(n)%name == x .and. folds(n)) then
                    if (risky) then
                        bad = .true.
                        return
                    end if
                    if (n <= size(ann)) then
                        if (ann(n)%ty == TT_INT .and. ann(n)%kind /= 0 .and. ann(n)%kind /= 4) then
                            bad = .true.
                            return
                        end if
                    end if
                end if
                inner = risky
                if (nodes(n)%kind == N_CALL .and. n <= size(ann)) then
                    if (ann(n)%callee == CALLEE_INTRINSIC) then
                        if (index(exact, '|'//nodes(n)%name//'|') == 0 .and. maybe_const(n)) inner = .true.
                    end if
                end if
                do k = 1, nkids(n)
                    if (uses_risky(kid(n, k), inner)) then
                        bad = .true.
                        return
                    end if
                end do
                return
            case (N_BINARY)
                op = nodes(n)%op
                inner = .false.
                if (op == OP_POW) inner = maybe_const(nodes(n)%a) .and. maybe_const(nodes(n)%b)
                bad = uses_risky(nodes(n)%a, risky .or. inner)
                if (op == OP_DIV) inner = maybe_const(nodes(n)%b)
                if (.not. bad) bad = uses_risky(nodes(n)%b, risky .or. inner)
                return
            case (N_UNARY, N_KWARG)
                bad = uses_risky(nodes(n)%a, risky)
                return
            end select
            ! (Not a unit a field names, such as a statement's own.)
            bad = uses_risky(part(nodes(n)%a), .false.) .or. uses_risky(part(nodes(n)%b), .false.) .or. &
                  uses_risky(part(nodes(n)%c), .false.) .or. uses_risky(part(nodes(n)%d), .false.)
            if (bad) return
            if (nodes(n)%kind == N_READ .or. nodes(n)%kind == N_PRINT) then
                bad = uses_risky(nodes(n)%op, .false.)
                if (bad) return
            end if
            do k = 1, nkids(n)
                if (uses_risky(kid(n, k), .false.)) then
                    bad = .true.
                    return
                end if
            end do
        end function uses_risky
        !> Whether expression n may be constant, so folded: it names no
        !> variable of u (a dummy, the result, or one declared without
        !> PARAMETER or an initializer), no element at a subscript that is not
        !> a literal, and no function but intrinsics.
        recursive logical function maybe_const(n) result(c)
            integer, value :: n
            integer :: k, v
            c = .false.
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_INT, N_REAL, N_LOGIC, N_STR)
                c = .true.
            case (N_CPLX, N_BINARY)
                c = maybe_const(nodes(n)%a) .and. maybe_const(nodes(n)%b)
            case (N_UNARY, N_KWARG)
                c = maybe_const(nodes(n)%a)
            case (N_NAME)
                c = .not. is_var(nodes(n)%name)
            case (N_ARRAY_CONS)
                if (nodes(n)%op /= 0) return
                do k = 1, nkids(n)
                    if (.not. maybe_const(kid(n, k))) return
                end do
                c = .true.
            case (N_CALL)
                if (n > size(ann)) return
                if (ann(n)%callee == CALLEE_INTRINSIC) then
                    do k = 1, nkids(n)
                        v = kid(n, k)
                        if (.not. maybe_const(v)) return
                    end do
                    c = .true.
                else if (ann(n)%callee == CALLEE_NONE) then
                    ! (An array element.)
                    c = folds(n) .and. .not. is_var(nodes(n)%name)
                end if
            end select
        end function maybe_const
        !> Whether nm is a variable of u: a dummy, the result, or declared
        !> without PARAMETER or an initializer.
        logical function is_var(nm) result(v)
            character(*), intent(in) :: nm
            integer :: k, m, st
            v = .true.
            if (nodes(u)%a /= 0) then
                if (any([(nodes(kid(nodes(u)%a, k))%name == nm, k=1, nkids(nodes(u)%a))])) return
            end if
            if (nodes(u)%name == nm) return
            if (nodes(u)%b /= 0) then
                if (nodes(nodes(u)%b)%name == nm) return
            end if
            do k = 1, nkids(u)
                st = kid(u, k)
                if (nodes(st)%kind /= N_DECL) cycle
                do m = 1, nkids(st)
                    if (nodes(kid(st, m))%name /= nm) cycle
                    if (iand(nodes(st)%ival, int(DECL_PARAMETER, kind=i8)) /= 0) then
                        v = .false.
                    else
                        v = nodes(kid(st, m))%a == 0
                    end if
                    return
                end do
            end do
            ! (Not declared here: maybe a constant of the host or a module.)
            v = .false.
        end function is_var
        !> Field value m, or 0 for a unit.
        integer function part(m)
            integer, value :: m
            part = m
            if (m <= 0 .or. m > size(nodes)) return
            select case (nodes(m)%kind)
            case (N_FILE, N_MODULE, N_PROGRAM, N_FUNCTION)
                part = 0
            end select
        end function part
        !> Whether reference n to x folds: the whole of it, or an element at
        !> constant subscripts.
        logical function folds(n) result(c)
            integer, value :: n
            integer :: k, s
            c = .true.
            if (nodes(n)%kind == N_NAME) return
            do k = 1, nkids(n)
                s = kid(n, k)
                if (nodes(s)%kind == N_UNARY) s = nodes(s)%a
                if (nodes(s)%kind /= N_INT) then
                    c = .false.
                    return
                end if
            end do
        end function folds
    end function fold_risky

    !> The variables of procedure u that keep a value between calls because
    !> they are given one (an initializer, or DATA written as one), marked to
    !> be written with SAVE, which they have anyway (F2018 8.5.16), so that
    !> the code says so: each written in a declaration of its own, as
    !> dinits are, so the attribute goes to no other entity.
    subroutine save_inits(u)
        integer, value :: u
        integer :: j, k, st, e
        type(dinit_t) :: f
        do k = 1, size(dinits)
            if (.not. dinits(k)%param) dinits(k)%save = .true.
        end do
        do j = 1, nkids(u)
            st = kid(u, j)
            if (nodes(st)%kind /= N_DECL) cycle
            if (iand(nodes(st)%ival, int(DECL_PARAMETER + DECL_SAVE, kind=i8)) /= 0) cycle
            do k = 1, nkids(st)
                e = kid(st, k)
                if (nodes(e)%a == 0) cycle
                if (dinit_of(st, nodes(e)%name) > 0) cycle
                f%name = nodes(e)%name
                f%decl = st
                f%init = ''
                f%param = .false.
                f%save = .true.
                dinits = [dinits, f]
            end do
        end do
    end subroutine save_inits

    !> The local variables of program or procedure u given a value by one of
    !> the unlabeled assignments that begin its executable part, a constant
    !> expression, and changed by nothing else in u (internal procedures
    !> included): added to dinits as named constants with that value, the
    !> assignment to dsets (left out). The assignment is reached once, before
    !> anything else, so the variable holds that value wherever it is used.
    !> A whole variable of intrinsic type, declared once with constant bounds
    !> and length (as init_constants asks) or typed implicitly, not a dummy
    !> or the function's result; the expression names only named constants
    !> declared before its declaration (none, for one typed implicitly).
    subroutine lead_constants(u)
        integer, value :: u
        integer :: j, k, st, decl, ent, at, i, e2
        integer(i8), parameter :: bad = int(DECL_PARAMETER + DECL_ALLOCATABLE + DECL_POINTER + DECL_TARGET + &
                                            DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT + &
                                            DECL_OPTIONAL + DECL_VOLATILE + DECL_EXTERNAL + DECL_PROTECTED + &
                                            DECL_VALUE + DECL_CLASS + DECL_BIND + DECL_LEN_STAR + &
                                            DECL_LEN_COLON + DECL_KIND + DECL_LEN + DECL_CONTIGUOUS, kind=i8)
        character(:), allocatable :: x
        integer, allocatable :: run(:)
        type(dinit_t) :: f
        logical :: ok, started
        if (.not. named_constants) return
        allocate (run(0))
        started = .false.
        do j = 1, nkids(u)
            st = kid(u, j)
            select case (nodes(st)%kind)
            case (N_DECL, N_ATTR, N_DATA, N_IMPLICIT_NONE, N_USE, N_COMMON, N_EQUIV, N_NAMELIST, N_INTERFACE, &
                  N_TYPEDEF, N_ACCESS, N_ENUM_TYPE)
                if (started) exit
                cycle
            case (N_ASSIGN)
                if (nodes(st)%label /= 0) exit
            case default
                exit
            end select
            started = .true.
            run = [run, st]
            if (nodes(nodes(st)%a)%kind /= N_NAME) cycle
            x = nodes(nodes(st)%a)%name
            ! (Not mentioned by an assignment before it, nor taken already.)
            if (any([(mentions(run(i), x), i=1, size(run) - 1)])) cycle
            if (any([(dinits(i)%name == x, i=1, size(dinits))])) cycle
            if (x == nodes(u)%name) cycle
            if (nodes(u)%b /= 0) then
                if (nodes(nodes(u)%b)%name == x) cycle
            end if
            if (nodes(u)%a /= 0) then
                if (any([(nodes(kid(nodes(u)%a, i))%name == x, i=1, nkids(nodes(u)%a))])) cycle
            end if
            ! (Its declaration, the only one.)
            decl = 0
            ent = 0
            at = 0
            ok = .true.
            do i = 1, nkids(u)
                select case (nodes(kid(u, i))%kind)
                case (N_COMMON, N_EQUIV, N_NAMELIST, N_ATTR, N_DATA)
                    if (mentions(kid(u, i), x)) ok = .false.
                case (N_DECL)
                    do e2 = 1, nkids(kid(u, i))
                        if (nodes(kid(kid(u, i), e2))%name /= x) cycle
                        if (decl /= 0) ok = .false.
                        decl = kid(u, i)
                        ent = kid(decl, e2)
                        at = i
                    end do
                end select
            end do
            if (.not. ok) cycle
            if (decl /= 0) then
                if (.not. decl_ok()) cycle
            else
                if (ann(nodes(st)%a)%ty == TT_NONE .or. ann(nodes(st)%a)%ty == TT_DERIVED) cycle
                if (ann(nodes(st)%a)%rank /= 0) cycle
            end if
            if (.not. const_ok(nodes(st)%b)) cycle
            ! (Defined by nothing else.)
            if (defined_elsewhere()) cycle
            if (element_passed(u, x)) cycle
            f%name = x
            f%decl = decl
            f%init = expr_text(nodes(st)%b)
            f%param = .true.
            dinits = [dinits, f]
            dsets = [dsets, st]
        end do
    contains
        !> The declaration allows a named constant: no attribute that one
        !> cannot have, intrinsic type, no initializer, constant bounds and
        !> length.
        logical function decl_ok() result(yes)
            integer :: sh, q, bnd
            yes = .false.
            if (iand(nodes(decl)%ival, bad) /= 0) return
            select case (nodes(decl)%op)
            case (BASE_DERIVED, BASE_PROCEDURE, BASE_TYPEOF, BASE_IMPLICIT)
                return
            end select
            if (nodes(ent)%a /= 0 .or. nodes(ent)%c /= 0) return
            if (nodes(decl)%c /= 0) then
                if (nodes(nodes(decl)%c)%kind /= N_INT) return
            end if
            sh = nodes(ent)%b
            if (sh == 0) sh = nodes(decl)%b
            if (sh /= 0) then
                if (nkids(sh) == 0) return
                do q = 1, nkids(sh)
                    bnd = kid(sh, q)
                    if (nodes(bnd)%kind == N_RANGE) then
                        if (nodes(bnd)%ival == 1 .or. nodes(bnd)%c /= 0) return
                        if (.not. lit(nodes(bnd)%a) .or. .not. lit(nodes(bnd)%b)) return
                    else if (.not. lit(bnd)) then
                        return
                    end if
                end do
            end if
            yes = .true.
        end function decl_ok

        logical function lit(n)
            integer, value :: n
            integer(i8) :: v
            lit = int_literal(n, v)
        end function lit

        !> Expression e is constant: literals (a named kind only one the
        !> declaration's kind names), operators, intrinsic functions, array
        !> constructors, and named constants declared before decl.
        recursive logical function const_ok(e) result(yes)
            integer, value :: e
            integer :: q, v, p
            character(:), allocatable :: t
            yes = .false.
            if (e <= 0 .or. e > size(ann)) return
            select case (nodes(e)%kind)
            case (N_INT, N_REAL, N_LOGIC, N_STR)
                t = nodes(e)%name
                p = index(t, '_', back=.true.)
                if (nodes(e)%kind == N_STR) then
                    p = 0
                    if (len(t) > 0) then
                        if (t(1:1) /= '"' .and. t(1:1) /= "'") p = index(t, '_')
                    end if
                end if
                if (p > 0) then
                    if (verify(t(p + 1:), '0123456789') /= 0) then
                        if (decl == 0) return
                        if (.not. mentions(nodes(decl)%a, t(p + 1:)) .and. .not. earlier(t(p + 1:))) return
                    end if
                end if
                yes = .true.
            case (N_CPLX)
                yes = const_ok(nodes(e)%a) .and. const_ok(nodes(e)%b)
            case (N_UNARY)
                if (nodes(e)%op == OP_DEFINED) return
                yes = const_ok(nodes(e)%a)
            case (N_BINARY)
                if (nodes(e)%op == OP_DEFINED) return
                yes = const_ok(nodes(e)%a) .and. const_ok(nodes(e)%b)
            case (N_CALL)
                ! (A standard intrinsic function a constant expression may
                ! reference, F2018 10.1.12: not one that asks about the
                ! program's run, its images or a variable's status.)
                if (ann(e)%callee /= CALLEE_INTRINSIC) return
                if (index(STANDARD_FUNCTIONS, ' '//nodes(e)%name//' ') == 0) return
                if (index(' allocated associated command_argument_count coshape extends_type_of failed_images '// &
                          'get_team image_index image_status is_contiguous lcobound null num_images present '// &
                          'same_type_as stopped_images team_number this_image ucobound ', &
                          ' '//nodes(e)%name//' ') > 0) return
                do q = 1, nkids(e)
                    v = kid(e, q)
                    if (nodes(v)%kind == N_KWARG) v = nodes(v)%a
                    if (.not. const_ok(v)) return
                end do
                yes = .true.
            case (N_ARRAY_CONS)
                if (nodes(e)%op /= 0) return
                do q = 1, nkids(e)
                    if (.not. const_ok(kid(e, q))) return
                end do
                yes = .true.
            case (N_NAME)
                if (decl == 0) return
                yes = earlier(nodes(e)%name)
            end select
        end function const_ok

        !> Name nm is a named constant declared in u before decl: a
        !> PARAMETER, or a variable taken as one (dinits) with its own
        !> declaration.
        logical function earlier(nm) result(yes)
            character(*), intent(in) :: nm
            integer :: q, d
            yes = .false.
            do q = 1, at - 1
                d = kid(u, q)
                if (nodes(d)%kind /= N_DECL) cycle
                if (.not. any([(nodes(kid(d, e2))%name == nm, e2=1, nkids(d))])) cycle
                if (iand(nodes(d)%ival, int(DECL_PARAMETER, kind=i8)) /= 0) yes = .true.
                if (dinit_of(d, nm) > 0) yes = dinits(dinit_of(d, nm))%param
                return
            end do
        end function earlier

        !> A statement of u other than st (internal procedures included) may
        !> define x.
        logical function defined_elsewhere() result(yes)
            integer :: was, q
            was = def_unit
            def_unit = u
            yes = .false.
            do q = 1, nkids(u)
                if (kid(u, q) == st) cycle
                if (stmt_defines(kid(u, q), x)) then
                    yes = .true.
                    exit
                end if
            end do
            def_unit = was
        end function defined_elsewhere
    end subroutine lead_constants

    !> Whether an element of array x is an actual argument of a procedure
    !> reference in the tree at n (other than of an intrinsic): sequence
    !> association, which an element of a named constant cannot give; or x
    !> is in the argument of IS_CONTIGUOUS or LOC, or of FINDLOC, which
    !> gfortran folds wrongly for a constant (compiler-bugs.md).
    recursive logical function element_passed(n, x) result(yes)
        integer, value :: n
        character(*), intent(in) :: x
        integer :: j, v
        logical :: call_like
        yes = .false.
        if (n <= 0 .or. n > size(nodes)) return
        call_like = nodes(n)%kind == N_CALL_STMT
        if (nodes(n)%kind == N_CALL .and. n <= size(ann)) then
            call_like = ann(n)%callee /= CALLEE_NONE .and. ann(n)%callee /= CALLEE_INTRINSIC
            ! (IS_CONTIGUOUS and LOC of a section of a constant differ from
            ! those of a variable's.)
            if (ann(n)%callee == CALLEE_INTRINSIC .and. &
                (nodes(n)%name == 'is_contiguous' .or. nodes(n)%name == 'loc' .or. &
                 nodes(n)%name == 'findloc')) then
                if (mentions(n, x)) then
                    yes = .true.
                    return
                end if
            end if
        end if
        if (call_like) then
            do j = 1, nkids(n)
                v = kid(n, j)
                if (nodes(v)%kind == N_KWARG) v = nodes(v)%a
                if (v <= 0 .or. v > size(ann)) cycle
                if (nodes(v)%kind /= N_CALL .or. ann(v)%callee /= CALLEE_NONE) cycle
                if (nodes(v)%name == x) then
                    yes = .true.
                    return
                end if
            end do
        end if
        ! (Of a program or procedure only its statements: its own fields are
        ! not all expressions.)
        if (nodes(n)%kind /= N_PROGRAM .and. nodes(n)%kind /= N_FUNCTION) &
            yes = element_passed(nodes(n)%a, x) .or. element_passed(nodes(n)%b, x) .or. &
                  element_passed(nodes(n)%c, x) .or. element_passed(nodes(n)%d, x)
        do j = 1, nkids(n)
            if (yes) return
            yes = element_passed(kid(n, j), x)
        end do
    end function element_passed

    !> Arrays that DATA sets initialize element by element (DATA IMACH(1)
    !> /2/, IMACH(2) /31/, ...), each element once, with constant subscripts
    !> and literal values: the whole value as an initializer (or named
    !> constant), as find_data_inits gives one array DATA initializes whole,
    !> where every set naming the array names only such elements (and of
    !> arrays that can all be so).
    subroutine element_inits(u, consts)
        integer, value :: u
        logical, intent(in) :: consts
        integer, allocatable :: arms(:)
        type(str_t), allocatable :: names(:), vals(:)
        logical, allocatable :: good(:), arm_ok(:)
        integer :: j, k, st, arm, q, a, nobj
        logical :: changed
        allocate (arms(0), names(0))
        ! The DATA sets of elements only (not already taken whole).
        do j = 1, nkids(u)
            st = kid(u, j)
            if (nodes(st)%kind /= N_DATA) cycle
            do k = 1, nkids(st)
                arm = kid(st, k)
                if (any(dsets == arm)) cycle
                nobj = nkids(nodes(arm)%a)
                if (nobj == 0) cycle
                if (.not. all([(nodes(kid(nodes(arm)%a, q))%kind == N_CALL, q=1, nobj)])) cycle
                arms = [arms, arm]
                do q = 1, nobj
                    if (name_at(nodes(kid(nodes(arm)%a, q))%name) == 0) &
                        names = [names, str_t(nodes(kid(nodes(arm)%a, q))%name)]
                end do
            end do
        end do
        if (size(names) == 0) return
        allocate (good(size(names)), arm_ok(size(arms)))
        good = .true.
        ! (Every value of each set a literal, one for each element.)
        do q = 1, size(arms)
            arm_ok(q) = expand_values(nodes(arms(q))%b, vals)
            if (arm_ok(q)) arm_ok(q) = size(vals) == nkids(nodes(arms(q))%a)
        end do
        do a = 1, size(names)
            good(a) = array_ok(names(a)%s)
        end do
        ! (A set with an array that cannot be taken keeps them all.)
        changed = .true.
        do while (changed)
            changed = .false.
            do q = 1, size(arms)
                if (all([(good(name_at(nodes(kid(nodes(arms(q))%a, k))%name)), k=1, nkids(nodes(arms(q))%a))])) &
                    cycle
                do k = 1, nkids(nodes(arms(q))%a)
                    if (good(name_at(nodes(kid(nodes(arms(q))%a, k))%name))) changed = .true.
                    good(name_at(nodes(kid(nodes(arms(q))%a, k))%name)) = .false.
                end do
            end do
        end do
        do a = 1, size(names)
            if (good(a)) call take(names(a)%s)
        end do
        do q = 1, size(arms)
            if (good(name_at(nodes(kid(nodes(arms(q))%a, 1))%name))) dsets = [dsets, arms(q)]
        end do
    contains
        integer function name_at(x) result(a)
            character(*), intent(in) :: x
            do a = 1, size(names)
                if (names(a)%s == x) return
            end do
            a = 0
        end function name_at

        !> The sets naming x, their elements of it at constant subscripts,
        !> covering it once: the values in array element order (into all).
        logical function array_ok(x) result(ok)
            character(*), intent(in) :: x
            ok = fill(x, .false.)
        end function array_ok

        subroutine take(x)
            character(*), intent(in) :: x
            logical :: dummy
            dummy = fill(x, .true.)
        end subroutine take

        logical function fill(x, add) result(ok)
            character(*), intent(in) :: x
            logical, intent(in) :: add
            type(str_t), allocatable :: got(:), v(:)
            logical, allocatable :: set(:)
            integer(i8), allocatable :: los(:), his(:)
            integer :: decl, sz, rk, nsets, first, q2, o, d, at
            integer(i8) :: sub, mult
            character(:), allocatable :: exts
            type(dinit_t) :: f
            ok = .false.
            nsets = 0
            first = 0
            do q2 = 1, size(arms)
                if (.not. any([(nodes(kid(nodes(arms(q2))%a, o))%name == x, o=1, nkids(nodes(arms(q2))%a))])) cycle
                if (.not. arm_ok(q2)) return
                nsets = nsets + 1
                do o = 1, nkids(nodes(arms(q2))%a)
                    if (nodes(kid(nodes(arms(q2))%a, o))%name == x .and. first == 0) first = kid(nodes(arms(q2))%a, o)
                end do
            end do
            if (.not. whole_candidate(u, first, decl, sz, rk, exts, nsets, los, his)) return
            if (rk == 0 .or. size(los) /= rk) return
            allocate (got(sz), set(sz))
            set = .false.
            do q2 = 1, size(arms)
                if (.not. any([(nodes(kid(nodes(arms(q2))%a, o))%name == x, o=1, nkids(nodes(arms(q2))%a))])) cycle
                if (.not. expand_values(nodes(arms(q2))%b, v)) return
                do o = 1, nkids(nodes(arms(q2))%a)
                    if (nodes(kid(nodes(arms(q2))%a, o))%name /= x) cycle
                    associate (e => kid(nodes(arms(q2))%a, o))
                        if (nkids(e) /= rk) return
                        at = 0
                        mult = 1
                        do d = 1, rk
                            if (.not. int_literal(kid(e, d), sub)) return
                            if (sub < los(d) .or. sub > his(d)) return
                            at = at + int((sub - los(d))*mult)
                            mult = mult*(his(d) - los(d) + 1)
                        end do
                        at = at + 1
                        if (set(at)) return
                        set(at) = .true.
                        got(at) = v(o)
                    end associate
                end do
            end do
            if (.not. all(set)) return
            if (.not. same_class(got, .true.)) return
            ok = .true.
            if (.not. add) return
            f%name = x
            f%decl = decl
            f%init = init_text(got, rk, exts)
            f%param = consts
            if (consts) f%param = .not. stmts_define(u, x)
            dinits = [dinits, f]
        end function fill
    end subroutine element_inits

    !> The values of a DATA set (N_ARGLIST v), each a literal (or a repeat
    !> count, a literal too, times one), one text for each value given.
    logical function expand_values(v, vals) result(ok)
        integer, value :: v
        type(str_t), allocatable, intent(out) :: vals(:)
        integer :: j, k, r
        integer(i8) :: cnt
        character(:), allocatable :: t
        allocate (vals(0))
        ok = .false.
        do j = 1, nkids(v)
            k = kid(v, j)
            cnt = 1
            if (nodes(k)%kind == N_KWARG) then
                if (.not. int_literal(nodes(k)%a, cnt)) return
                if (cnt < 0 .or. cnt > 100000) return
                k = nodes(k)%b
            end if
            if (len(value_class(k)) == 0) return
            if (size(vals) + cnt > 100000) return
            t = expr_text(k)
            vals = [vals, (str_t(t), r=1, int(cnt))]
        end do
        ok = .true.
    end function expand_values

    !> The class of literal k (its type and kind as written), or '' when it
    !> is not a literal or has a named kind (which might be declared after
    !> the declaration that takes the value).
    recursive function value_class(k0) result(c)
        integer, value :: k0
        character(:), allocatable :: c, t
        integer :: k, p
        k = k0
        c = ''
        if (nodes(k)%kind == N_UNARY) then
            if (nodes(k)%op /= OP_NEG .and. nodes(k)%op /= OP_PLUS) return
            if (nodes(k)%ival == 1) return
            k = nodes(k)%a
            if (nodes(k)%kind /= N_INT .and. nodes(k)%kind /= N_REAL) return
        end if
        select case (nodes(k)%kind)
        case (N_INT, N_REAL)
            t = nodes(k)%name
            p = index(t, '_')
            if (p > 0) then
                if (verify(t(p + 1:), '0123456789') /= 0) return
            end if
            if (nodes(k)%kind == N_INT) then
                c = 'i'
            else if (scan(t, 'dD') > 0) then
                c = 'd'
            else
                c = 'r'
            end if
            if (p > 0) c = c//t(p + 1:)
        case (N_STR)
            if (nodes(k)%b /= 0) return
            c = 's'
        case (N_LOGIC)
            if (len(nodes(k)%name) > 0) then
                if (verify(nodes(k)%name, '0123456789') /= 0) return
            end if
            c = 'l'//nodes(k)%name
        case (N_CPLX)
            if (len(value_class(nodes(k)%a)) == 0 .or. len(value_class(nodes(k)%b)) == 0) return
            c = 'z'
        end select
    end function value_class

    !> Whether the value texts can be the items of one array constructor
    !> (when array): literals of one type and kind. (A scalar takes any.)
    logical function same_class(vals, array) result(ok)
        type(str_t), intent(in) :: vals(:)
        logical, intent(in) :: array
        integer :: j
        ok = .true.
        if (.not. array .or. size(vals) <= 1) return
        if (all([(vals(j)%s == vals(1)%s, j=1, size(vals))])) return
        do j = 2, size(vals)
            if (text_class(vals(j)%s) /= text_class(vals(1)%s)) ok = .false.
        end do
    end function same_class

    !> The class of a literal by its text, as value_class gives it.
    function text_class(t) result(c)
        character(*), intent(in) :: t
        character(:), allocatable :: c, u
        integer :: p
        u = t
        if (u(1:1) == '-' .or. u(1:1) == '+') u = u(2:)
        p = index(u, '_')
        if (u(1:1) == "'" .or. u(1:1) == '"') then
            c = 's'
        else if (u(1:1) == '(') then
            c = 'z'
        else if (u(1:1) == '.') then
            c = 'l'
            if (p > 0) c = c//u(p + 1:)
        else
            if (scan(u, '.eEdD') == 0) then
                c = 'i'
            else if (scan(u, 'dD') > 0) then
                c = 'd'
            else
                c = 'r'
            end if
            if (p > 0) c = c//u(p + 1:)
        end if
    end function text_class

    !> The initializer from value texts vals of a variable of rank r (and
    !> extents exts, "e1, e2"): the value for a scalar, or for an array whose
    !> values are all one; else an array constructor (SPREAD for a run of 4
    !> or more; with a type spec for CHARACTER values of different lengths,
    !> the longest, as each element is padded or cut to the variable's
    !> length as DATA does), reshaped for rank 2 or more.
    function init_text(vals, r, exts) result(s)
        type(str_t), intent(in) :: vals(:)
        integer, value :: r
        character(*), intent(in) :: exts
        character(:), allocatable :: s
        integer :: j, m, longest
        logical :: uneven
        if (all([(vals(j)%s == vals(1)%s, j=1, size(vals))])) then
            s = vals(1)%s
            return
        end if
        uneven = .false.
        longest = 0
        if (text_class(vals(1)%s) == 's') then
            longest = maxval([(str_length(vals(j)%s), j=1, size(vals))])
            uneven = any([(str_length(vals(j)%s) /= longest, j=1, size(vals))])
        end if
        s = ''
        j = 1
        do while (j <= size(vals))
            m = j
            do while (m < size(vals))
                if (vals(m + 1)%s /= vals(j)%s) exit
                m = m + 1
            end do
            if (len(s) > 0) s = s//', '
            if (m - j + 1 >= 4) then
                s = s//'spread('//vals(j)%s//', dim=1, ncopies='//int_str(int(m - j + 1, kind=i8))//')'
                j = m + 1
            else
                s = s//vals(j)%s
                j = j + 1
            end if
        end do
        if (uneven) s = 'character(len='//int_str(int(longest, kind=i8))//') :: '//s
        s = '['//s//']'
        if (r > 1) s = 'reshape('//s//', ['//exts//'])'
    end function init_text

    !> The length of the value of CHARACTER literal t ('...' or "...", its
    !> quote doubled inside).
    integer function str_length(t) result(n)
        character(*), intent(in) :: t
        integer :: j
        n = 0
        j = 2
        do while (j < len(t))
            n = n + 1
            if (t(j:j) == t(1:1)) j = j + 1
            j = j + 1
        end do
    end function str_length

    !> Whether DATA object o (in unit u) is a whole variable that can take its
    !> value as an initializer: a name, of a variable declared once in u (or
    !> typed implicitly) with no attribute that forbids it, of intrinsic type,
    !> with constant bounds, not in COMMON, EQUIVALENCE or a NAMELIST, and
    !> initialized by this DATA set only. Its declaration (0: implicit),
    !> size, rank and extents ("e1, e2"). With sets: o is an element of the
    !> array (an N_CALL), which that many DATA sets initialize, and los and
    !> his its bounds.
    logical function whole_candidate(u, o, decl, sz, rk, exts, sets, los, his) result(ok)
        integer, value :: u, o
        integer, intent(out) :: decl, sz, rk
        character(:), allocatable, intent(out) :: exts
        integer, intent(in), optional :: sets
        integer(i8), allocatable, intent(out), optional :: los(:), his(:)
        integer :: j, k, st, sh, nsets, b
        integer(i8) :: lo, hi
        integer(i8), parameter :: bad = int(DECL_PARAMETER + DECL_ALLOCATABLE + DECL_POINTER + DECL_TARGET + &
                                            DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT + &
                                            DECL_OPTIONAL + DECL_VOLATILE + DECL_EXTERNAL + DECL_PROTECTED + &
                                            DECL_VALUE + DECL_CLASS + DECL_BIND + DECL_LEN_STAR + &
                                            DECL_LEN_COLON + DECL_KIND + DECL_LEN, kind=i8)
        character(:), allocatable :: x
        ok = .false.
        decl = 0
        sz = 1
        rk = 0
        exts = ''
        if (present(los)) allocate (los(0), his(0))
        if (present(sets)) then
            if (nodes(o)%kind /= N_CALL) return
        else
            if (nodes(o)%kind /= N_NAME) return
        end if
        x = nodes(o)%name
        nsets = 0
        sh = 0
        do j = 1, nkids(u)
            st = kid(u, j)
            select case (nodes(st)%kind)
            case (N_COMMON, N_EQUIV, N_NAMELIST)
                if (data_in_common .and. nodes(st)%kind == N_COMMON) cycle
                if (mentions(st, x)) return
            case (N_DATA)
                do k = 1, nkids(st)
                    if (mentions(nodes(kid(st, k))%a, x)) nsets = nsets + 1
                end do
            case (N_DECL)
                do k = 1, nkids(st)
                    if (nodes(kid(st, k))%name /= x) cycle
                    if (decl /= 0) return
                    decl = st
                    sh = nodes(kid(st, k))%b
                    if (sh == 0) sh = nodes(st)%b
                    if (nodes(kid(st, k))%c /= 0) return
                end do
            end select
        end do
        if (present(sets)) then
            if (nsets /= sets .or. sh == 0) return
        else
            if (nsets /= 1) return
        end if
        if (decl /= 0) then
            if (iand(nodes(decl)%ival, bad) /= 0) return
            select case (nodes(decl)%op)
            case (BASE_DERIVED, BASE_PROCEDURE, BASE_TYPEOF)
                return
            case (BASE_IMPLICIT)
                if (ann(decl)%ty == TT_NONE .or. ann(decl)%ty == TT_DERIVED) return
            end select
        end if
        if (sh /= 0) then
            if (nkids(sh) == 0) return
            rk = nkids(sh)
            do j = 1, rk
                b = kid(sh, j)
                lo = 1
                if (nodes(b)%kind == N_RANGE) then
                    if (nodes(b)%ival == 1 .or. nodes(b)%c /= 0) return
                    if (.not. bound(nodes(b)%a, lo)) return
                    if (.not. bound(nodes(b)%b, hi)) return
                else
                    if (.not. bound(b, hi)) return
                end if
                if (hi < lo) return
                if (present(los)) then
                    los = [los, lo]
                    his = [his, hi]
                end if
                if (real(sz, kind=kind(1d0))*real(hi - lo + 1, kind=kind(1d0)) > 100000) return
                sz = sz*int(hi - lo + 1)
                if (j > 1) exts = exts//', '
                exts = exts//int_str(hi - lo + 1)
            end do
        end if
        ok = .true.
    contains
        logical function bound(e, v)
            integer, value :: e
            integer(i8), intent(out) :: v
            bound = int_literal(e, v)
            if (.not. bound .and. data_in_common .and. e > 0) call unit_const_int(e, u, v, bound)
        end function bound
    end function whole_candidate

    !> The value of INTEGER literal n (or its negation), when it is one.
    logical function int_literal(n, v) result(ok)
        integer, value :: n
        integer(i8), intent(out) :: v
        integer :: k, p, ios
        character(:), allocatable :: t
        ok = .false.
        v = 0
        if (n <= 0) return
        k = n
        if (nodes(k)%kind == N_UNARY) then
            if (nodes(k)%op /= OP_NEG .and. nodes(k)%op /= OP_PLUS) return
            k = nodes(k)%a
        end if
        if (nodes(k)%kind /= N_INT) return
        t = nodes(k)%name
        p = index(t, '_')
        if (p > 0) t = t(1:p - 1)
        read (t, *, iostat=ios) v
        if (ios /= 0) return
        if (nodes(n)%kind == N_UNARY) then
            if (nodes(n)%op == OP_NEG) v = -v
        end if
        ok = .true.
    end function int_literal

    !> Whether name x appears anywhere in the tree at n (a node named x, of
    !> any kind; the IOMSG= and SIZE= of READ and WRITE too).
    recursive logical function mentions(n, x) result(yes)
        integer, value :: n
        character(*), intent(in) :: x
        integer :: j
        yes = .false.
        if (n <= 0 .or. n > size(nodes)) return
        if (allocated(nodes(n)%name)) then
            if (nodes(n)%name == x) then
                yes = .true.
                return
            end if
        end if
        yes = mentions(nodes(n)%a, x) .or. mentions(nodes(n)%b, x) .or. mentions(nodes(n)%c, x) .or. &
              mentions(nodes(n)%d, x)
        if (yes) return
        if (nodes(n)%kind == N_READ .or. nodes(n)%kind == N_PRINT) then
            yes = mentions(nodes(n)%op, x)
            if (nodes(n)%kind == N_READ .and. .not. yes) yes = mentions(int(nodes(n)%ival), x)
            if (yes) return
        end if
        do j = 1, nkids(n)
            if (mentions(kid(n, j), x)) then
                yes = .true.
                return
            end if
        end do
    end function mentions

    !> Whether a statement of unit u (or of its internal procedures) may
    !> define variable x: conservatively, any use of it that is not plainly
    !> a reference to its value.
    logical function stmts_define(u, x) result(yes)
        integer, value :: u
        character(*), intent(in) :: x
        integer :: was
        was = def_unit
        def_unit = u
        yes = kids_define(u, x)
        def_unit = was
    end function stmts_define

    !> Whether statement st may define x (see stmts_define).
    recursive logical function stmt_defines(st, x) result(yes)
        integer, value :: st
        character(*), intent(in) :: x
        integer :: j, k
        yes = .false.
        if (st <= 0) return
        select case (nodes(st)%kind)
        case (N_DECL, N_TYPEDEF, N_ATTR, N_DATA, N_INTERFACE, N_USE, N_ACCESS, N_IMPLICIT_NONE, N_ENUM_TYPE, &
              N_EXIT, N_CYCLE, N_CONTINUE)
            return
        case (N_ASSIGN, N_FORALL_PUSH)
            if (designator_base(nodes(st)%a) == x) then
                yes = .true.
            else
                yes = expr_defines(nodes(st)%a, x) .or. expr_defines(nodes(st)%b, x)
            end if
        case (N_PRINT)
            yes = mentions(nodes(st)%b, x) .or. mentions(nodes(st)%c, x) .or. mentions(nodes(st)%op, x)
            if (.not. yes) yes = expr_defines(nodes(st)%a, x) .or. expr_defines(nodes(st)%d, x)
            do j = 1, nkids(st)
                if (yes) return
                yes = expr_defines(kid(st, j), x)
            end do
        case (N_DO)
            yes = designator_base(nodes(st)%a) == x
            if (.not. yes) yes = expr_defines(nodes(st)%b, x) .or. expr_defines(nodes(st)%c, x) .or. &
                                 expr_defines(nodes(st)%d, x)
            if (.not. yes) yes = kids_define(st, x)
        case (N_CALL_STMT)
            if (nodes(st)%a /= 0) then
                if (designator_base(nodes(st)%a) == x .or. expr_defines(nodes(st)%a, x)) then
                    yes = .true.
                    return
                end if
            end if
            yes = actuals_define(st, x)
        case (N_ASSOCIATE)
            k = nodes(st)%a
            do j = 1, nkids(k)
                if (designator_base(nodes(kid(k, j))%a) == x .or. expr_defines(nodes(kid(k, j))%a, x)) then
                    yes = .true.
                    return
                end if
            end do
            yes = kids_define(st, x)
        case (N_SELECT_TYPE, N_SELECT_RANK)
            yes = designator_base(nodes(st)%a) == x .or. expr_defines(nodes(st)%a, x)
            do j = 1, nkids(st)
                if (yes) return
                yes = kids_define(kid(st, j), x)
            end do
        case (N_IF, N_WHERE)
            do j = 1, nkids(st)
                k = kid(st, j)
                if (yes) return
                yes = expr_defines(nodes(k)%a, x)
                if (.not. yes) yes = kids_define(k, x)
            end do
        case (N_SELECT)
            yes = expr_defines(nodes(st)%a, x)
            do j = 1, nkids(st)
                k = kid(st, j)
                if (yes) return
                yes = expr_defines(nodes(k)%a, x)
                if (.not. yes) yes = kids_define(k, x)
            end do
        case (N_DO_WHILE, N_DO_FOREVER, N_GOTO, N_ARITH_IF, N_STOP, N_RETURN)
            yes = expr_defines(nodes(st)%a, x)
            if (.not. yes) yes = kids_define(st, x)
        case (N_BLOCK)
            yes = mentions(nodes(st)%a, x)
            if (.not. yes) yes = kids_define(st, x)
        case (N_CONTAINS)
            ! (Internal procedures: their statements, which may define x by
            ! host association.)
            do j = 1, nkids(st)
                if (yes) return
                yes = kids_define(kid(st, j), x)
            end do
        case default
            ! (READ, OPEN, ALLOCATE, pointer assignment, FORALL, DO
            ! CONCURRENT, NAMELIST, ...: any mention.)
            yes = mentions(st, x)
        end select
    end function stmt_defines

    !> Whether a statement among the kids of n may define x.
    recursive logical function kids_define(n, x) result(yes)
        integer, value :: n
        character(*), intent(in) :: x
        integer :: j
        yes = .false.
        do j = 1, nkids(n)
            if (stmt_defines(kid(n, j), x)) then
                yes = .true.
                return
            end if
        end do
    end function kids_define

    !> Whether the actual arguments of call n (a CALL, or a reference to a
    !> procedure that may define them) may define x: x, an element or a
    !> part of it as an argument; or an expression that may.
    recursive logical function actuals_define(n, x) result(yes)
        integer, value :: n
        character(*), intent(in) :: x
        integer :: j, v
        yes = .false.
        do j = 1, nkids(n)
            v = kid(n, j)
            if (nodes(v)%kind == N_KWARG) v = nodes(v)%a
            if (designator_base(v) == x) then
                if (keeps_arg(n, j)) cycle
                yes = .true.
                return
            end if
            if (expr_defines(v, x)) then
                yes = .true.
                return
            end if
        end do
    end function actuals_define

    !> Whether call n (in unit def_unit) of an external procedure of the
    !> file, or of an internal procedure of def_unit, keeps its j-th actual
    !> argument: the dummy is INTENT(IN), declared or as the typing pass
    !> finds it.
    logical function keeps_arg(n, j) result(yes)
        integer, value :: n, j
        integer :: p, args, q, e
        yes = .false.
        if (def_unit <= 0) return
        if (nodes(kid(n, j))%kind == N_KWARG) return
        q = pdum_iface(def_unit, nodes(n)%name)
        if (q > 0) then
            yes = iface_arg_in(q, j)
            return
        end if
        p = file_procedure(def_unit, nodes(n)%name)
        if (p <= 0) p = internal_named(def_unit, nodes(n)%name)
        if (p <= 0) return
        args = nodes(p)%a
        if (args <= 0) return
        if (j > nkids(args)) return
        do q = 1, nkids(p)
            if (nodes(kid(p, q))%kind /= N_DECL) cycle
            do e = 1, nkids(kid(p, q))
                if (nodes(kid(kid(p, q), e))%name /= nodes(kid(args, j))%name) cycle
                if (iand(nodes(kid(p, q))%ival, int(DECL_INTENT_IN, kind=i8)) /= 0) yes = .true.
            end do
        end do
        if (.not. yes) yes = dummy_in(p, nodes(kid(args, j))%name)
    end function keeps_arg

    !> The internal procedure of unit u named nm, or 0.
    integer function internal_named(u, nm) result(p)
        integer, value :: u
        character(*), intent(in) :: nm
        integer :: j, k, c
        p = 0
        do j = 1, nkids(u)
            c = kid(u, j)
            if (nodes(c)%kind /= N_CONTAINS) cycle
            do k = 1, nkids(c)
                if (.not. allocated(nodes(kid(c, k))%name)) cycle
                if (nodes(kid(c, k))%name == nm) p = kid(c, k)
            end do
        end do
    end function internal_named

    !> The variable designator e names (x in x, x(i), x(i)(1:2), x%c), or ''.
    recursive function designator_base(e) result(s)
        integer, value :: e
        character(:), allocatable :: s
        s = ''
        if (e <= 0 .or. e > size(nodes)) return
        select case (nodes(e)%kind)
        case (N_NAME)
            s = nodes(e)%name
        case (N_CALL)
            ! (A reference the typing pass did not see: as an array element.)
            if (callee_of(e) == CALLEE_NONE .or. e > size(ann)) s = nodes(e)%name
        case (N_SUBSTR, N_COMPONENT, N_COINDEX)
            s = designator_base(nodes(e)%a)
        end select
    end function designator_base

    !> What call e references (CALLEE_NONE ...): for a node the typing pass
    !> did not see, as for a procedure, which may define its arguments.
    integer function callee_of(e) result(c)
        integer, value :: e
        c = CALLEE_PROC
        if (allocated(ann)) then
            if (e <= size(ann)) c = ann(e)%callee
        end if
    end function callee_of

    !> Whether expression e may define x: as an argument of a reference to a
    !> procedure that is not intrinsic or a statement function, or as the
    !> variable of an implied DO.
    recursive logical function expr_defines(e, x) result(yes)
        integer, value :: e
        character(*), intent(in) :: x
        integer :: j
        yes = .false.
        if (e <= 0 .or. e > size(nodes)) return
        select case (nodes(e)%kind)
        case (N_CALL)
            if (callee_of(e) == CALLEE_PROC .and. nodes(e)%name /= x) then
                yes = actuals_define(e, x)
                return
            end if
        case (N_IMPLIED_DO)
            if (designator_base(nodes(e)%a) == x) then
                yes = .true.
                return
            end if
        case (N_COMPONENT)
            ! (A type-bound function's arguments.)
            if (actuals_define(e, x)) then
                yes = .true.
                return
            end if
        case (N_INT, N_REAL, N_STR, N_LOGIC, N_NAME, N_BOZ)
            return
        end select
        yes = expr_defines(nodes(e)%a, x) .or. expr_defines(nodes(e)%b, x) .or. expr_defines(nodes(e)%c, x) .or. &
              expr_defines(nodes(e)%d, x)
        do j = 1, nkids(e)
            if (yes) return
            yes = expr_defines(kid(e, j), x)
        end do
    end function expr_defines

    ! ------------------------------------------------------------------ GO TO
    !> up and pos: the node each node is a kid of, and its index there, for
    !> the tree at n.
    recursive subroutine link_kids(n)
        integer, value :: n
        integer :: j, c
        do j = 1, nkids(n)
            c = kid(n, j)
            if (c <= 0 .or. c > size(up)) cycle
            if (up(c) /= 0) cycle
            up(c) = n
            pos(c) = j
            call link_kids(c)
        end do
    end subroutine link_kids

    !> The program unit (N_PROGRAM, N_FUNCTION, N_MODULE) node n is in, its
    !> scope for labels, or 0 when not known.
    integer function unit_of(n) result(u)
        integer, value :: n
        u = n
        do while (u > 0 .and. u <= size(up))
            select case (nodes(u)%kind)
            case (N_PROGRAM, N_FUNCTION, N_MODULE)
                return
            end select
            u = up(u)
        end do
        u = 0
    end function unit_of

    !> Whether label l of a statement of unit u is still referred to: by a
    !> reference of the unit (or one whose unit is not known) that the
    !> restructuring has not replaced.
    logical function label_live(l, u) result(yes)
        integer, value :: l, u
        integer :: i
        yes = .false.
        if (l <= 0) return
        if (l > size(first_ref)) then
            yes = .true.
            return
        end if
        i = first_ref(l)
        do while (i > 0)
            if (.not. ref_done(i) .and. (ref_unit(i) == u .or. ref_unit(i) == 0 .or. u == 0)) then
                yes = .true.
                return
            end if
            i = next_ref(i)
        end do
    end function label_live

    !> Whether node n is in the statements from to to of p (a kid of p there,
    !> or in one); top: that kid.
    logical function within(n, p, from, to, top) result(yes)
        integer, value :: n, p, from, to
        integer, intent(out), optional :: top
        integer :: x
        yes = .false.
        x = n
        do while (x > 0 .and. x <= size(up))
            if (up(x) == p) then
                yes = pos(x) >= from .and. pos(x) <= to
                if (present(top)) top = x
                return
            end if
            x = up(x)
        end do
    end function within

    !> Whether every live reference (of unit u) to the label of each
    !> statement from m1 to m2 of p comes from the statements from to to.
    logical function labels_closed(p, m1, m2, from, to, u) result(ok)
        integer, value :: p, m1, m2, from, to, u
        integer :: m, l, i
        ok = .true.
        do m = m1, m2
            l = nodes(kid(p, m))%label
            if (l <= 0) cycle
            if (l > size(first_ref)) then
                ok = .false.
                return
            end if
            i = first_ref(l)
            do while (i > 0)
                if (.not. ref_done(i) .and. (ref_unit(i) == u .or. ref_unit(i) == 0)) then
                    if (.not. within(ref_node(i), p, from, to)) then
                        ok = .false.
                        return
                    end if
                end if
                i = next_ref(i)
            end do
        end do
    end function labels_closed

    !> Whether every live reference (of unit u) to label l is from node d.
    logical function only_from(l, d, u) result(ok)
        integer, value :: l, d, u
        integer :: i
        ok = .false.
        if (l <= 0 .or. l > size(first_ref)) return
        i = first_ref(l)
        do while (i > 0)
            if (.not. ref_done(i) .and. (ref_unit(i) == u .or. ref_unit(i) == 0)) then
                if (ref_node(i) /= d) return
            end if
            i = next_ref(i)
        end do
        ok = .true.
    end function only_from

    !> The references of node n replaced: n written as act (GOTO_DROPPED,
    !> GOTO_CYCLE, GOTO_EXIT) if it is a GO TO.
    subroutine replace_refs(n, act)
        integer, value :: n, act
        integer :: i
        do i = 1, nref
            if (ref_node(i) == n) ref_done(i) = .true.
        end do
        if (n <= size(goto_as)) goto_as(n) = act
    end subroutine replace_refs

    !> The label GO TO statement s branches to (0 if it is not one).
    integer function goto_label(s) result(l)
        integer, value :: s
        l = 0
        if (nodes(s)%kind /= N_GOTO) return
        if (nodes(s)%op == 1) return
        l = int(nodes(s)%ival)
    end function goto_label

    !> For IF (c) GO TO l: l, the condition c and the GO TO g (0 if s is not
    !> such a statement).
    integer function if_goto(s, c, g) result(l)
        integer, value :: s
        integer, intent(out) :: c, g
        integer :: arm
        l = 0
        c = 0
        g = 0
        if (nodes(s)%kind /= N_IF) return
        if (nodes(s)%ival /= 1 .or. nkids(s) /= 1) return
        arm = kid(s, 1)
        if (nkids(arm) /= 1) return
        g = kid(arm, 1)
        l = goto_label(g)
        if (l == 0) then
            g = 0
            return
        end if
        c = nodes(arm)%a
    end function if_goto

    !> The index of the statement from from to to of p with label l, or 0.
    integer function label_at(p, l, from, to) result(m)
        integer, value :: p, l, from, to
        do m = max(from, 1), min(to, nkids(p))
            if (nodes(kid(p, m))%label == l) return
        end do
        m = 0
    end function label_at

    !> Blocks of statements that only a GO TO leads to, moved to that GO TO
    !> (not with --keep-goto): a labelled statement that the one before it
    !> never falls into (a GO TO, RETURN or STOP), up to the next RETURN or
    !> STOP of its statement list (or the end of a subprogram, then with a
    !> RETURN), whose label only one GO TO refers to and
    !> whose other statements nothing outside it branches to. IF (c) GO TO
    !> l becomes an IF construct of the block; GO TO l, the block itself.
    !> As the block ends the flow of control, nothing else changes; it is
    !> then where it is used, and its GO TO is gone.
    subroutine move_blocks()
        integer :: x, l, p, j, u, g, i, cnt, e, m, st, s, q, iq, prev_line, ret
        integer, allocatable :: blk(:), rest(:)
        logical :: as_if
        nmv = 0
        nmv_stack = 0
        if (allocated(mv_lo)) deallocate (mv_lo, mv_hi, mv_stack, mv_saved, mv_entered)
        allocate (mv_lo(16), mv_hi(16), mv_stack(16), mv_saved(16), mv_entered(16))
        mv_entered = .false.
        if (allocated(cmt_done)) deallocate (cmt_done)
        allocate (cmt_done(nlines + 1))
        cmt_done = .false.
        if (keep_goto) return
        do x = fresh_start, size(up)
            if (up(x) <= 0) cycle
            l = nodes(x)%label
            if (l <= 0 .or. l > size(first_ref)) cycle
            p = up(x)
            j = pos(x)
            if (j < 2 .or. j > nkids(p)) cycle
            if (kid(p, j) /= x) cycle
            if (.not. transfers(kid(p, j - 1))) cycle
            u = unit_of(p)
            ! The one reference: a GO TO.
            g = 0
            cnt = 0
            i = first_ref(l)
            do while (i > 0)
                if (.not. ref_done(i) .and. (ref_unit(i) == u .or. ref_unit(i) == 0)) then
                    cnt = cnt + 1
                    g = ref_node(i)
                end if
                i = next_ref(i)
            end do
            if (cnt /= 1 .or. g > size(up)) cycle
            if (goto_label(g) /= l) cycle
            q = up(g)
            if (q <= 0) cycle
            if (pos(g) < 1 .or. pos(g) > nkids(q)) cycle
            if (kid(q, pos(g)) /= g) cycle
            ! Where it goes: IF (c) GO TO l, or GO TO l in a statement list.
            s = up(q)
            as_if = .false.
            if (nodes(q)%kind == N_ARM .and. s > 0) then
                as_if = nodes(s)%kind == N_IF .and. nodes(s)%ival == 1
            end if
            if (as_if) then
                if (nkids(q) /= 1 .or. hoisted(s)) cycle
            else
                if (label_live(nodes(g)%label, u) .or. hoisted(g)) cycle
            end if
            ! The block: from x to the next RETURN or STOP, or to the end of
            ! a subprogram (a RETURN then added).
            e = 0
            ret = 0
            do m = j, nkids(p)
                st = kid(p, m)
                if (.not. movable(st)) exit
                if (nodes(st)%kind == N_RETURN .or. nodes(st)%kind == N_STOP) then
                    if (transfers(st)) e = m
                    exit
                end if
                if (transfers(st)) exit
            end do
            if (m > nkids(p) .and. nodes(p)%kind == N_FUNCTION) then
                e = nkids(p)
                ret = -1
            end if
            if (e == 0) cycle
            if (within(g, p, j, e)) cycle
            if (.not. labels_closed(p, j + 1, e, j, e, u)) cycle
            if (defines_do_variable(q, p, j, e)) cycle
            ! Moved.
            prev_line = nodes(kid(p, j - 1))%line
            blk = [(kid(p, m), m = j, e)]
            if (ret /= 0) then
                ret = new_node(N_RETURN, nodes(kid(p, e))%line, nodes(kid(p, e))%col)
                ! (Not where the tables of nodes are too small for it.)
                if (ret > size(up)) cycle
                nodes(ret)%name = ''
                blk = [blk, ret]
            end if
            rest = [(kid(p, m), m = 1, j - 1), (kid(p, m), m = e + 1, nkids(p))]
            call set_kid_list(p, rest)
            if (as_if) then
                nodes(s)%ival = 0
                if (.not. allocated(nodes(s)%name)) nodes(s)%name = ''
                call set_kid_list(q, blk)
            else
                iq = pos(g)
                rest = [(kid(q, m), m = 1, iq - 1), blk, (kid(q, m), m = iq + 1, nkids(q))]
                call set_kid_list(q, rest)
            end if
            call replace_refs(g, GOTO_MOVED)
            up(g) = 0
            if (nmv == size(mv_lo)) then
                mv_lo = [mv_lo, mv_lo]
                mv_hi = [mv_hi, mv_hi]
                mv_entered = [mv_entered, mv_entered]
            end if
            nmv = nmv + 1
            ! (Past blocks moved from between, which the statement before
            ! it in the list now is before.)
            do m = 1, nmv - 1
                if (mv_hi(m) > prev_line .and. mv_hi(m) < nodes(x)%line) prev_line = mv_hi(m)
            end do
            mv_lo(nmv) = prev_line + 1
            mv_hi(nmv) = nodes(blk(size(blk)))%line
            mv_entered(nmv) = .false.
        end do
    contains
        !> Whether statement st may be moved into a construct: an
        !> executable statement.
        logical function movable(st)
            integer, value :: st
            select case (nodes(st)%kind)
            case (N_ASSIGN, N_IF, N_DO, N_DO_WHILE, N_DO_FOREVER, N_EXIT, N_CYCLE, N_PRINT, N_STOP, &
                  N_CONTINUE, N_CALL_STMT, N_RETURN, N_SELECT, N_READ, N_IOCTL, N_GOTO, N_ARITH_IF, &
                  N_ALLOCATE, N_DEALLOCATE, N_PTR_ASSIGN, N_NULLIFY)
                movable = .true.
            case default
                movable = .false.
            end select
        end function movable
    end subroutine move_blocks

    !> Small blocks that end the flow of control written at each GO TO that
    !> leads to them (not with --keep-goto): a labelled statement and at
    !> most two more, simple ones (assignments, CALL, WRITE, CONTINUE), up
    !> to a RETURN or STOP or the end of a subprogram (a RETURN then added),
    !> when every reference to its label is such a GO TO (see goto_site),
    !> none in a DO loop whose variable it may define. The block is left out
    !> of its place unless the statement before it falls into it. The same
    !> statements are in each list (shared), written each time.
    subroutine copy_tails()
        integer :: x, l, p, j, u, i, e, m, st, g, cnt, nlive, prev_line, ret, k
        integer, allocatable :: blk(:), sites(:), rest(:)
        logical :: ok, fallen
        if (allocated(shared)) deallocate (shared, copy_written)
        allocate (shared(size(nodes)), copy_written(size(nodes)))
        shared = .false.
        copy_written = .false.
        if (keep_goto) return
        do x = fresh_start, size(up)
            if (up(x) <= 0) cycle
            l = nodes(x)%label
            if (l <= 0 .or. l > size(first_ref)) cycle
            if (shared(x)) cycle
            p = up(x)
            j = pos(x)
            if (j < 1 .or. j > nkids(p)) cycle
            if (kid(p, j) /= x) cycle
            u = unit_of(p)
            ! The block.
            e = 0
            ret = 0
            cnt = 0
            ok = .true.
            do m = j, nkids(p)
                st = kid(p, m)
                cnt = cnt + 1
                if (cnt > 3 .or. .not. simple(st)) then
                    ok = .false.
                    exit
                end if
                if (m > j .and. label_live(nodes(st)%label, u)) then
                    ok = .false.
                    exit
                end if
                if (transfers(st)) then
                    e = m
                    exit
                end if
            end do
            if (e == 0) then
                if (.not. ok .or. nodes(p)%kind /= N_FUNCTION .or. cnt > 2) cycle
                e = nkids(p)
                ret = -1
            end if
            ! The GO TOs: every reference.
            nlive = 0
            sites = [integer ::]
            i = first_ref(l)
            do while (i > 0)
                if (.not. ref_done(i) .and. (ref_unit(i) == u .or. ref_unit(i) == 0)) then
                    nlive = nlive + 1
                    g = ref_node(i)
                    if (goto_site(g, l)) then
                        if (.not. defines_do_variable(up(g), p, j, e)) sites = [sites, g]
                    end if
                end if
                i = next_ref(i)
            end do
            if (size(sites) == 0 .or. size(sites) /= nlive) cycle
            fallen = j == 1
            if (.not. fallen) fallen = .not. transfers(kid(p, j - 1))
            prev_line = nodes(x)%line - 1
            if (j > 1) prev_line = nodes(kid(p, j - 1))%line
            blk = [(kid(p, m), m = j, e)]
            if (ret /= 0) then
                ret = new_node(N_RETURN, nodes(kid(p, e))%line, nodes(kid(p, e))%col)
                ! (Not where the tables of nodes are too small for it.)
                if (ret > size(up)) cycle
                nodes(ret)%name = ''
                blk = [blk, ret]
            end if
            if (.not. fallen) then
                rest = [(kid(p, m), m = 1, j - 1), (kid(p, m), m = e + 1, nkids(p))]
                call set_kid_list(p, rest)
            end if
            do k = 1, size(sites)
                call put_at_goto(sites(k), blk)
            end do
            shared(blk) = .true.
            call add_move_range(prev_line, nodes(x)%line, nodes(blk(size(blk)))%line)
        end do
    contains
        !> Whether statement st may be in a copied block.
        logical function simple(st)
            integer, value :: st
            simple = .false.
            if (nodes(st)%branches /= 0 .or. hoisted(st)) return
            select case (nodes(st)%kind)
            case (N_ASSIGN, N_CALL_STMT, N_PRINT, N_CONTINUE, N_RETURN)
                simple = .true.
            case (N_STOP)
                simple = transfers(st)
            end select
        end function simple
    end subroutine copy_tails

    !> Whether node g is GO TO l where a block can be written in its place:
    !> the statement of a logical IF (made an IF construct of the block),
    !> or a statement of a list that nothing branches to.
    logical function goto_site(g, l) result(ok)
        integer, value :: g, l
        integer :: q, s
        ok = .false.
        if (g <= 0 .or. g > size(up)) return
        if (goto_label(g) /= l) return
        q = up(g)
        if (q <= 0) return
        if (pos(g) < 1 .or. pos(g) > nkids(q)) return
        if (kid(q, pos(g)) /= g) return
        s = up(q)
        if (nodes(q)%kind == N_ARM .and. s > 0) then
            if (nodes(s)%kind == N_IF .and. nodes(s)%ival == 1) then
                ok = nkids(q) == 1 .and. .not. hoisted(s)
                return
            end if
        end if
        ok = .not. label_live(nodes(g)%label, unit_of(q)) .and. .not. hoisted(g)
    end function goto_site

    !> Statements blk written in place of GO TO g (a goto_site): IF (c) GO
    !> TO l made an IF construct of them, a GO TO replaced by them.
    subroutine put_at_goto(g, blk)
        integer, value :: g
        integer, intent(in) :: blk(:)
        integer :: q, s, iq, m
        integer, allocatable :: rest(:)
        q = up(g)
        s = up(q)
        if (nodes(q)%kind == N_ARM .and. nodes(s)%kind == N_IF .and. nodes(s)%ival == 1) then
            nodes(s)%ival = 0
            if (.not. allocated(nodes(s)%name)) nodes(s)%name = ''
            call set_kid_list(q, blk)
        else
            iq = pos(g)
            rest = [(kid(q, m), m = 1, iq - 1), blk, (kid(q, m), m = iq + 1, nkids(q))]
            call set_kid_list(q, rest)
        end if
        call replace_refs(g, GOTO_MOVED)
        up(g) = 0
    end subroutine put_at_goto

    !> The source lines of a block written elsewhere (mv_lo, mv_hi): after
    !> line prev_line (past blocks moved from between) up to hi; first, the
    !> line of its first statement.
    subroutine add_move_range(prev_line, first, hi)
        integer, value :: prev_line, first, hi
        integer :: m
        if (nmv == size(mv_lo)) then
            mv_lo = [mv_lo, mv_lo]
            mv_hi = [mv_hi, mv_hi]
            mv_entered = [mv_entered, mv_entered]
        end if
        nmv = nmv + 1
        do m = 1, nmv - 1
            if (mv_hi(m) > prev_line .and. mv_hi(m) < first) prev_line = mv_hi(m)
        end do
        mv_lo(nmv) = prev_line + 1
        mv_hi(nmv) = hi
        mv_entered(nmv) = .false.
    end subroutine add_move_range

    !> `--newunit`: a free-unit search (as Burkardt's GET_UNIT: a subroutine
    !> whose one dummy it sets from an INQUIRE (UNIT=, OPENED=) loop) called
    !> only to open a file on the unit it finds is left out, and the OPEN
    !> given NEWUNIT= (F2008), with which the processor picks a free unit
    !> itself. Where the next statement of the block that mentions the
    !> variable is OPEN (UNIT=variable) with FILE= or STATUS='SCRATCH', as
    !> NEWUNIT= needs; the search, if nothing else calls it, is then left out.
    subroutine plan_newunits(root)
        integer, value :: root
        character(:), allocatable :: finders
        integer :: i, j, u, cur
        logical :: inq, other
        finders = '|'
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_FUNCTION) then
                if (unit_search(u)) finders = finders//nodes(u)%name//'|'
            else if (nodes(u)%kind == N_MODULE) then
                do j = 1, nkids(u)
                    if (nodes(kid(u, j))%kind /= N_FUNCTION) cycle
                    if (unit_search(kid(u, j))) finders = finders//nodes(kid(u, j))%name//'|'
                end do
            end if
        end do
        if (finders == '|') return
        call walk(root)
    contains
        !> Whether procedure u is a free-unit search.
        logical function unit_search(u) result(yes)
            integer, value :: u
            integer :: args
            yes = .false.
            if (nodes(u)%op /= 1) return
            args = nodes(u)%a
            if (args <= 0) return
            if (nkids(args) /= 1) return
            inq = .false.
            other = .false.
            cur = u
            call scan(u)
            yes = inq .and. .not. other
        end function unit_search

        !> In the tree of n, of procedure cur: inq, whether an INQUIRE (UNIT=,
        !> OPENED=) is there; other, whether other I/O, a CALL, a STOP or an
        !> internal procedure is.
        recursive subroutine scan(n)
            integer, value :: n
            integer :: q
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_IOCTL)
                if (nodes(n)%name == 'inquire' .and. has_spec(n, 'unit') .and. has_spec(n, 'opened')) then
                    inq = .true.
                else
                    other = .true.
                end if
            case (N_READ, N_PRINT, N_CALL_STMT, N_STOP)
                other = .true.
            end select
            if (nodes(n)%kind /= N_FUNCTION .or. n == cur) then
                do q = 1, nkids(n)
                    call scan(kid(n, q))
                end do
            else
                other = .true.
            end if
        end subroutine scan

        !> The statement lists in the tree of n: each call of a search that
        !> pairs with an OPEN after it. Not in a unit copied as written
        !> (.not. unit_ok), whose text keeps its calls, so the search stays.
        recursive subroutine walk(n)
            integer, value :: n
            integer :: k
            if (n <= 0 .or. n > size(nodes)) return
            if ((nodes(n)%kind == N_FUNCTION .or. nodes(n)%kind == N_PROGRAM) .and. n <= size(unit_ok)) then
                if (.not. unit_ok(n)) return
            end if
            k = 1
            do while (k <= nkids(n))
                if (.not. paired(n, k)) then
                    call walk(kid(n, k))
                    k = k + 1
                end if
            end do
        end subroutine walk

        !> Whether statement k of n is such a call, then left out of n and its
        !> OPEN given NEWUNIT=.
        logical function paired(n, k) result(done)
            integer, value :: n, k
            integer :: s, v, j, o, spec, u, w, nopen
            integer, allocatable :: reopen(:)
            logical :: is_open
            character(:), allocatable :: var
            done = .false.
            s = kid(n, k)
            if (nodes(s)%kind /= N_CALL_STMT .or. nodes(s)%label /= 0 .or. nodes(s)%a /= 0) return
            if (index(finders, '|'//nodes(s)%name//'|') == 0 .or. nkids(s) /= 1) return
            v = kid(s, 1)
            if (nodes(v)%kind /= N_NAME) return
            var = nodes(v)%name
            o = 0
            do j = k + 1, nkids(n)
                if (mentions(kid(n, j), var)) then
                    o = kid(n, j)
                    exit
                end if
            end do
            if (o == 0) return
            if (nodes(o)%kind /= N_IOCTL .or. nodes(o)%name /= 'open') return
            spec = spec_of(o, 'unit')
            if (spec == 0) return
            if (nodes(nodes(spec)%a)%kind /= N_NAME) return
            if (nodes(nodes(spec)%a)%name /= var) return
            if (.not. has_spec(o, 'file') .and. .not. scratch(o)) return
            ! (Not where the unit's value is used otherwise, as printed in a
            ! message: NEWUNIT= gives another number.)
            u = unit_of(s)
            if (u > 0) then
                do j = 1, nkids(u)
                    if (.not. unit_only(kid(u, j), var)) return
                end do
            end if
            ! (The unit opened again after a CLOSE, as Burkardt's codes write
            ! three files on one unit: each OPEN given NEWUNIT=, since a
            ! NEWUNIT= number is not valid once closed. Not where an OPEN of
            ! it is elsewhere, or reopens it without a CLOSE.)
            reopen = [integer ::]
            is_open = .true.
            do j = k + 1, nkids(n)
                w = kid(n, j)
                if (w == o) cycle
                if (nodes(w)%kind == N_IOCTL) then
                    if (unit_is(w, var)) then
                        if (nodes(w)%name == 'close') then
                            is_open = .false.
                        else if (nodes(w)%name == 'open') then
                            if (is_open .or. .not. (has_spec(w, 'file') .or. scratch(w))) return
                            reopen = [reopen, w]
                            is_open = .true.
                        end if
                    end if
                end if
            end do
            if (u > 0) then
                nopen = 0
                do j = 1, nkids(u)
                    nopen = nopen + opens_of(kid(u, j), var)
                end do
                if (nopen /= size(reopen) + 1) return
            end if
            ! (The specifiers found first: the OPENs may share nodes.)
            do j = 1, size(reopen)
                reopen(j) = spec_of(reopen(j), 'unit')
            end do
            do j = 1, size(reopen)
                if (reopen(j) > 0) nodes(reopen(j))%name = 'newunit'
            end do
            nodes(spec)%name = 'newunit'
            call set_kid_list(n, [(kid(n, j), j = 1, k - 1), (kid(n, j), j = k + 1, nkids(n))])
            done = .true.
        end function paired

        !> Whether the tree of statement t uses variable var only as a unit
        !> (of OPEN, CLOSE, INQUIRE, READ, WRITE), as the argument of a
        !> free-unit search, or in declarations.
        recursive logical function unit_only(t, var) result(ok)
            integer, value :: t
            character(*), intent(in) :: var
            integer :: q, w
            ok = .true.
            if (t <= 0 .or. t > size(nodes)) return
            select case (nodes(t)%kind)
            case (N_DECL, N_ATTR, N_DATA, N_IMPLICIT_NONE, N_USE, N_COMMON, N_EQUIV, N_INTERFACE)
                return
            case (N_CALL_STMT)
                if (index(finders, '|'//nodes(t)%name//'|') > 0 .and. nkids(t) == 1) return
            case (N_PRINT, N_READ)
                w = nodes(t)%b
                if (w > 0) then
                    if (nodes(w)%kind /= N_NAME) ok = .not. mentions(w, var)
                end if
                ok = ok .and. .not. (mentions(nodes(t)%a, var) .or. mentions(nodes(t)%c, var) .or. &
                                     mentions(nodes(t)%d, var) .or. mentions(nodes(t)%op, var))
                if (nodes(t)%kind == N_READ) ok = ok .and. .not. mentions(int(nodes(t)%ival), var)
                do q = 1, nkids(t)
                    if (mentions(kid(t, q), var)) ok = .false.
                end do
                return
            case (N_IOCTL)
                do q = 1, nkids(t)
                    w = kid(t, q)
                    if (nodes(w)%kind == N_KWARG) then
                        if ((nodes(w)%name == 'unit' .or. nodes(w)%name == 'newunit') .and. nodes(w)%a > 0) then
                            if (nodes(nodes(w)%a)%kind == N_NAME) cycle
                        end if
                    end if
                    if (mentions(w, var)) ok = .false.
                end do
                return
            case (N_NAME)
                ok = nodes(t)%name /= var
                return
            end select
            ok = unit_only(nodes(t)%a, var) .and. unit_only(nodes(t)%b, var) .and. &
                 unit_only(nodes(t)%c, var) .and. unit_only(nodes(t)%d, var)
            do q = 1, nkids(t)
                if (.not. ok) return
                ok = unit_only(kid(t, q), var)
            end do
        end function unit_only

        !> Whether I/O statement w (OPEN, CLOSE, ...) has UNIT=var.
        logical function unit_is(w, var) result(yes)
            integer, value :: w
            character(*), intent(in) :: var
            integer :: q
            yes = .false.
            q = spec_of(w, 'unit')
            if (q == 0) return
            if (nodes(q)%a <= 0) return
            if (nodes(nodes(q)%a)%kind /= N_NAME) return
            yes = nodes(nodes(q)%a)%name == var
        end function unit_is

        !> The number of OPEN statements with UNIT=var in the tree of t.
        recursive integer function opens_of(t, var) result(c)
            integer, value :: t
            character(*), intent(in) :: var
            integer :: q
            c = 0
            if (t <= 0 .or. t > size(nodes)) return
            if (nodes(t)%kind == N_IOCTL) then
                if (nodes(t)%name == 'open' .and. unit_is(t, var)) c = 1
                return
            end if
            do q = 1, nkids(t)
                c = c + opens_of(kid(t, q), var)
            end do
        end function opens_of

        !> The specifier name of I/O statement n, or 0.
        integer function spec_of(n, name) result(r)
            integer, value :: n
            character(*), intent(in) :: name
            integer :: q
            r = 0
            do q = 1, nkids(n)
                if (nodes(kid(n, q))%kind /= N_KWARG) cycle
                if (nodes(kid(n, q))%name == name) r = kid(n, q)
            end do
        end function spec_of

        logical function has_spec(n, name)
            integer, value :: n
            character(*), intent(in) :: name
            has_spec = spec_of(n, name) > 0
        end function has_spec

        !> Whether OPEN n has STATUS='SCRATCH'.
        logical function scratch(n) result(yes)
            integer, value :: n
            integer :: q
            yes = .false.
            q = spec_of(n, 'status')
            if (q == 0) return
            if (nodes(nodes(q)%a)%kind /= N_STR) return
            yes = lower(trim(nodes(nodes(q)%a)%name)) == 'scratch'
        end function scratch
    end subroutine plan_newunits

    !> The statements of node n: list, their up and pos.
    subroutine set_kid_list(n, list)
        integer, value :: n
        integer, intent(in) :: list(:)
        integer :: k
        nodes(n)%kids = list
        nodes(n)%nk = size(list)
        do k = 1, size(list)
            up(list(k)) = n
            pos(list(k)) = k
        end do
    end subroutine set_kid_list

    !> Whether statements from to to of p may define the variable of a
    !> DO construct around list n, which they must not inside it.
    logical function defines_do_variable(n, p, from, to) result(yes)
        integer, value :: n, p, from, to
        integer :: d, k
        character(:), allocatable :: v
        yes = .false.
        d = n
        do while (d > 0 .and. d <= size(up))
            if (nodes(d)%kind == N_DO .and. nodes(d)%a > 0) then
                if (allocated(nodes(nodes(d)%a)%name)) then
                    v = nodes(nodes(d)%a)%name
                    do k = from, to
                        if (stmt_defines(kid(p, k), v)) then
                            yes = .true.
                            return
                        end if
                    end do
                end if
            end if
            d = up(d)
        end do
    end function defines_do_variable

    !> GO TOs leaving a DO construct written as CYCLE and EXIT: GO TO its
    !> terminal CONTINUE (DO 10 ... 10 CONTINUE), the next iteration, as
    !> CYCLE; GO TO the statement after it as EXIT. Through other loops
    !> around the GO TO within it, the construct is given a name
    !> (loopLABEL) for them.
    subroutine loop_jumps()
        integer :: i, g, l, x, d, lp, last, inner, u
        logical :: as_cycle
        do i = 1, nref
            if (ref_done(i)) cycle
            g = ref_node(i)
            if (g > size(up)) cycle
            l = goto_label(g)
            if (l <= 0) cycle
            if (up(g) <= 0) cycle
            u = ref_unit(i)
            ! The loops around it, innermost first, until one it leaves.
            lp = 0
            inner = 0
            as_cycle = .false.
            x = g
            do while (x > 0 .and. x <= size(up))
                d = up(x)
                if (d <= 0) exit
                select case (nodes(d)%kind)
                case (N_DO, N_DO_WHILE, N_DO_FOREVER)
                    if (inner == 0) inner = d
                    last = kid(d, nkids(d))
                    if (nodes(last)%kind == N_CONTINUE .and. nodes(last)%label == l) then
                        lp = d
                        as_cycle = .true.
                        exit
                    end if
                    if (up(d) > 0) then
                        if (pos(d) < nkids(up(d))) then
                            if (kid(up(d), pos(d)) == d .and. nodes(kid(up(d), pos(d) + 1))%label == l) then
                                lp = d
                                exit
                            end if
                        end if
                    end if
                case (N_DO_CONCURRENT, N_FORALL, N_WHERE, N_FUNCTION, N_PROGRAM, N_MODULE)
                    exit
                end select
                x = d
            end do
            if (lp == 0) cycle
            if (lp /= inner) then
                ! (Named, for the loops between.)
                if (len(nodes(lp)%name) == 0) call name_loop(lp, l, u)
                if (len(nodes(lp)%name) == 0) cycle
            end if
            if (as_cycle) then
                call replace_refs(g, GOTO_CYCLE)
            else
                call replace_refs(g, GOTO_EXIT)
            end if
            goto_loop(g) = lp
        end do
    contains
        !> A construct name for loop d, left for label l, in unit u: loopL
        !> with L the label of its terminal statement (else l), or with a
        !> suffix where the unit has that name; none if all are taken.
        subroutine name_loop(d, l, u)
            integer, value :: d, l, u
            character(:), allocatable :: nm
            integer :: t
            if (u <= 0) return
            if (nodes(kid(d, nkids(d)))%label > 0) l = nodes(kid(d, nkids(d)))%label
            do t = 0, 9
                nm = 'loop'//int_str(int(l, kind=i8))
                if (t > 0) nm = nm//'_'//int_str(int(t, kind=i8))
                if (.not. mentions(u, nm)) then
                    nodes(d)%name = nm
                    return
                end if
            end do
        end subroutine name_loop
    end subroutine loop_jumps

    !> For CYCLE or EXIT written for GO TO st: the name of the construct it
    !> belongs to, where that is named (with a blank before it).
    function loop_name(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        s = ''
        if (st > size(goto_loop)) return
        if (goto_loop(st) <= 0) return
        if (len(nodes(goto_loop(st))%name) > 0) s = ' '//nodes(goto_loop(st))%name
    end function loop_name

    !> The label of the statement control goes to after statement m of
    !> list p (when it does not branch): the next one's, or where a GO TO
    !> that is next goes; after the last of an IF or CASE block, the
    !> statement after the construct. 0 when it has no label, or is the
    !> next iteration of a loop or the end of the unit.
    recursive integer function flow_next_label(p, m) result(l)
        integer, value :: p, m
        integer :: s, c
        l = 0
        if (p <= 0 .or. p > size(up)) return
        if (m < nkids(p)) then
            s = kid(p, m + 1)
            l = nodes(s)%label
            if (l == 0 .and. nodes(s)%kind == N_GOTO) then
                if (s <= size(goto_as)) then
                    if (goto_as(s) == GOTO_KEPT .or. goto_as(s) == GOTO_DROPPED) l = goto_label(s)
                end if
            end if
            return
        end if
        ! (The end of a block.)
        c = up(p)
        if (c <= 0) return
        select case (nodes(p)%kind)
        case (N_ARM)
            if (nodes(c)%kind /= N_IF) return
        case (N_CASE)
            if (nodes(c)%kind /= N_SELECT) return
        case default
            return
        end select
        if (up(c) <= 0) return
        if (pos(c) < 1 .or. pos(c) > nkids(up(c))) return
        if (kid(up(c), pos(c)) /= c) return
        l = flow_next_label(up(c), pos(c))
    end function flow_next_label

    !> Whether statement s ends the flow of control: GO TO, STOP, RETURN.
    logical function transfers(s)
        integer, value :: s
        select case (nodes(s)%kind)
        case (N_GOTO)
            transfers = nodes(s)%op /= 1
        case (N_STOP)
            transfers = nodes(s)%ival /= 2
        case (N_RETURN)
            transfers = .true.
        case default
            transfers = .false.
        end select
    end function transfers

    !> Whether actual argument q of CALL statement or function reference st
    !> (of the unit being written) is passed in a copy, sfort_copy<k>, assigned
    !> just before the statement: it cannot be changed
    !> (arg_fixed), and the backend makes the dummy it is given, of an
    !> external procedure of the file, INTENT(INOUT) (copyable_dummy); t,
    !> the dummy's type, of the temporary.
    logical function copy_arg(st, q, t) result(yes)
        integer, value :: st, q
        type(tinfo_t), intent(out) :: t
        integer :: p, a, args
        character(:), allocatable :: dn
        yes = .false.
        if (.not. arg_fixed(st, q)) return
        p = file_procedure(cur_u, nodes(st)%name)
        if (p <= 0) return
        a = kid(st, q)
        if (nodes(a)%kind == N_KWARG) then
            dn = nodes(a)%name
        else
            args = nodes(p)%a
            if (args <= 0) return
            if (q > nkids(args)) return
            dn = nodes(kid(args, q))%name
        end if
        if (.not. copyable_dummy(p, dn)) return
        if (dummy_intent_declared(p, dn) /= 0) return
        if (intent_for(p, dn) /= 3) return
        t = name_tinfo(p, dn)
        yes = .true.
    end function copy_arg

    !> Whether node n is a statement that has hoisted parts (written before
    !> it), which the restructuring leaves as they are.
    logical function hoisted(n)
        integer, value :: n
        hoisted = .false.
        if (n > 0 .and. n <= size(hoist_no)) hoisted = hoist_no(n) /= 0
    end function hoisted

    !> Whether node n, a GO TO in the statements of p, is inside a DO
    !> construct (or another loop) within them, where CYCLE and EXIT would
    !> belong to that loop.
    logical function in_inner_loop(n, p) result(yes)
        integer, value :: n, p
        integer :: x
        yes = .false.
        x = n
        do while (x > 0 .and. x <= size(up))
            if (x == p) return
            select case (nodes(x)%kind)
            case (N_DO, N_DO_WHILE, N_DO_FOREVER, N_DO_CONCURRENT, N_FORALL, N_WHERE)
                yes = .true.
                return
            end select
            x = up(x)
        end do
        yes = .true.
    end function in_inner_loop

    !> Logical expression c negated, as text: a relation by the opposite
    !> operator where that is exact (flipped), .NOT. x as x, .EQV. as .NEQV.
    !> and the reverse, else .not. (c).
    function negated(c) result(s)
        integer, value :: c
        character(:), allocatable :: s
        integer :: x, top
        if (nodes(c)%kind == N_UNARY .and. nodes(c)%op == OP_NOT) then
            s = expr_text(nodes(c)%a)
            return
        end if
        if (flipped(c, s)) return
        if (demorgan(c, s, top)) return
        x = c
        do while (nodes(x)%kind == N_UNARY .and. nodes(x)%ival == 1)
            x = nodes(x)%a
        end do
        if (nodes(x)%kind == N_BINARY .and. (nodes(x)%op == OP_EQV .or. nodes(x)%op == OP_NEQV)) then
            if (.not. is_specific(x)) then
                s = expr_text(nodes(x)%a)//merge(' .neqv. ', ' .eqv.  ', nodes(x)%op == OP_EQV)
                s = trim(s)//' '//expr_text(nodes(x)%b)
                return
            end if
        end if
        select case (nodes(c)%kind)
        case (N_NAME, N_LOGIC, N_CALL)
            s = '.not. '//expr_text(c)
        case default
            s = '.not. ('//expr_text(c)//')'
        end select
    end function negated

    !> Condition c of an IF or DO WHILE, as text: .NOT. x as negated gives
    !> x, so that .not. (a == 1 .or. a == 2) is a /= 1 .and. a /= 2.
    function cond_text(c) result(s)
        integer, value :: c
        character(:), allocatable :: s
        if (nodes(c)%kind == N_UNARY .and. nodes(c)%op == OP_NOT .and. nodes(c)%ival /= 1) then
            if (c <= size(ann)) then
                if (.not. is_specific(c)) then
                    s = negated(nodes(c)%a)
                    return
                end if
            end if
        end if
        s = expr_text(c)
    end function cond_text

    !> .AND. and .OR. of relations c negated by De Morgan's laws, where every
    !> relation flips exactly (flipped): .not. (a == 1 .or. a == 2) as
    !> a /= 1 .and. a /= 2. top: the operator at the top of s (OP_AND,
    !> OP_OR, or 0 for a relation).
    recursive logical function demorgan(c, s, top) result(yes)
        integer, value :: c
        character(:), allocatable, intent(out) :: s
        integer, intent(out) :: top
        character(:), allocatable :: sa, sb
        integer :: x, ta, tb
        yes = .false.
        top = 0
        x = c
        do while (nodes(x)%kind == N_UNARY .and. nodes(x)%ival == 1)
            x = nodes(x)%a
        end do
        if (nodes(x)%kind /= N_BINARY) return
        if (nodes(x)%op /= OP_AND .and. nodes(x)%op /= OP_OR) then
            yes = flipped(x, s)
            return
        end if
        if (x <= size(ann)) then
            if (is_specific(x)) return
        end if
        if (.not. demorgan(nodes(x)%a, sa, ta)) return
        if (.not. demorgan(nodes(x)%b, sb, tb)) return
        ! (.AND. becomes .OR. and the reverse; an .OR. inside an .AND. in
        ! parentheses.)
        if (nodes(x)%op == OP_AND) then
            top = OP_OR
            s = sa//' .or. '//sb
        else
            top = OP_AND
            if (ta == OP_OR) sa = '('//sa//')'
            if (tb == OP_OR) sb = '('//sb//')'
            s = sa//' .and. '//sb
        end if
        yes = .true.
    end function demorgan

    !> Relation c (in parentheses or not) negated by the opposite operator,
    !> where that is exact: == and /= of intrinsic types; <, <=, >, >= of
    !> INTEGER or CHARACTER operands (not REAL ones, for which a NaN makes
    !> both false). Not a defined operator.
    logical function flipped(c, s) result(yes)
        integer, value :: c
        character(:), allocatable, intent(out) :: s
        character(:), allocatable :: op
        integer :: x, ta, tb
        logical :: order
        yes = .false.
        x = c
        do while (nodes(x)%kind == N_UNARY .and. nodes(x)%ival == 1)
            x = nodes(x)%a
        end do
        if (nodes(x)%kind /= N_BINARY) return
        if (nodes(x)%a > size(ann) .or. nodes(x)%b > size(ann) .or. x > size(ann)) return
        if (is_specific(x)) return
        ta = ann(nodes(x)%a)%ty
        tb = ann(nodes(x)%b)%ty
        if (ta == TT_DERIVED .or. tb == TT_DERIVED .or. ta == TT_NONE .or. tb == TT_NONE) return
        order = (ta == TT_INT .or. ta == TT_CHAR) .and. (tb == TT_INT .or. tb == TT_CHAR)
        op = ''
        select case (nodes(x)%op)
        case (OP_EQ); op = ' /= '
        case (OP_NE); op = ' == '
        case (OP_LT); if (order) op = ' >= '
        case (OP_LE); if (order) op = ' > '
        case (OP_GT); if (order) op = ' <= '
        case (OP_GE); if (order) op = ' < '
        end select
        if (len(op) == 0) return
        s = expr_text(nodes(x)%a)//op//expr_text(nodes(x)%b)
        yes = .true.
    end function flipped

    !> Whether expression e can be evaluated more than once with no effect
    !> but its value: names, literals, operators, array elements and
    !> intrinsic functions of such.
    recursive logical function plain_expr(e) result(ok)
        integer, value :: e
        integer :: j, v
        ok = .false.
        if (e <= 0 .or. e > size(ann)) return
        select case (nodes(e)%kind)
        case (N_NAME, N_INT, N_REAL, N_LOGIC, N_STR)
            ok = .true.
        case (N_UNARY)
            ok = plain_expr(nodes(e)%a)
        case (N_BINARY)
            ok = plain_expr(nodes(e)%a) .and. plain_expr(nodes(e)%b)
        case (N_CALL)
            if (ann(e)%callee /= CALLEE_NONE .and. ann(e)%callee /= CALLEE_INTRINSIC) return
            do j = 1, nkids(e)
                v = kid(e, j)
                if (nodes(v)%kind == N_KWARG) v = nodes(v)%b
                if (.not. plain_expr(v)) return
            end do
            ok = .true.
        end select
    end function plain_expr

    !> Statements k, k+1, ... (to at most) of p assigning elements of one
    !> rank-1 array with consecutive constant subscripts, written as one
    !> assignment to the section: a(1:3) = 0 where the values are the same,
    !> else a(1:3) = [x, y, z], converted to the array's type and kind. At
    !> least 2, where the assignment fits on a line, and only where that is
    !> the same: no value refers to the
    !> array or calls a procedure that is not intrinsic (plain_expr), no
    !> statement but the first has a label something branches to, and no
    !> comment is among them; not CHARACTER or derived type, nor an array in
    !> EQUIVALENCE. The index of the last statement written, or 0 (none).
    integer function element_run(p, k, to) result(e)
        integer, value :: p, k, to
        integer :: j, st, t, v, lo, n, ty, kd, prev_line, q, width, least
        character(:), allocatable :: arr, vals, same, text, best, cv
        logical :: all_same
        type(tinfo_t) :: ti
        e = 0
        if (.not. join_elements) return
        least = 2
        width = JOIN_WIDTH - 4*min(depth, 10)
        if (.not. elem_target(kid(p, k), arr, lo, ty, kd)) return
        if (len(comment_on(nodes(kid(p, k))%line)) > 0) return
        if (ty == TT_CHAR .or. ty == TT_DERIVED .or. ty == TT_NONE) return
        ti = name_tinfo(cur_u, arr)
        if (ti%rank /= 1 .or. in_equivalence(arr)) return
        vals = ''
        same = ''
        all_same = .true.
        best = ''
        n = 0
        prev_line = nodes(kid(p, k))%line
        do j = k, to
            st = kid(p, j)
            if (j > k) then
                if (.not. elem_target(st, cv, q, v, t)) exit
                if (cv /= arr .or. q /= lo + n .or. v /= ty .or. t /= kd) exit
                if (labelled(st)) exit
                if (len(comment_on(nodes(st)%line)) > 0) exit
                if (comment_between(prev_line, nodes(st)%line)) exit
            end if
            if (st <= size(shared)) then
                if (shared(st)) exit
            end if
            v = nodes(st)%b
            if (.not. plain_expr(v)) exit
            if (mentions_name(v, arr)) exit
            cv = converted(v, ty, kd)
            if (len(cv) == 0) exit
            if (n == 0) then
                same = expr_text(v)
            else if (expr_text(v) /= same) then
                all_same = .false.
            end if
            if (n > 0) vals = vals//', '
            vals = vals//cv
            n = n + 1
            prev_line = nodes(st)%line
            if (all_same) then
                text = arr//'('//int_str(int(lo, kind=i8))//':'//int_str(int(lo + n - 1, kind=i8))//') = '//same
            else
                text = arr//'('//int_str(int(lo, kind=i8))//':'//int_str(int(lo + n - 1, kind=i8))//') = ['//vals//']'
            end if
            if (len(label_of(kid(p, k))) + len(text) > width) exit
            if (n >= least) then
                best = text
                e = j
            end if
        end do
        if (e == 0) return
        call comments_before(nodes(kid(p, k))%line)
        call put(label_of(kid(p, k))//best)
        cmt_last = max(cmt_last, nodes(kid(p, e))%line)
    contains
        !> Whether statement x assigns a(c), c an integer constant: a's name
        !> as written, c, and the element's type and kind.
        logical function elem_target(x, nm, c, ety, ekd) result(yes)
            integer, value :: x
            character(:), allocatable, intent(out) :: nm
            integer, intent(out) :: c, ety, ekd
            integer :: tg, sb
            yes = .false.
            nm = ''
            c = 0
            ety = 0
            ekd = 0
            if (nodes(x)%kind /= N_ASSIGN) return
            if (stmt_fn_def(x)) return
            tg = nodes(x)%a
            if (nodes(tg)%kind /= N_CALL .or. nkids(tg) /= 1 .or. tg > size(ann)) return
            if (ann(tg)%callee /= CALLEE_NONE .or. ann(tg)%rank /= 0) return
            sb = kid(tg, 1)
            if (nodes(sb)%kind /= N_INT) return
            if (.not. allocated(nodes(sb)%name)) return
            if (verify(nodes(sb)%name, '0123456789') /= 0 .or. len(nodes(sb)%name) > 8) return
            read (nodes(sb)%name, *) c
            nm = expr_text(tg)
            nm = nm(1:index(nm, '(') - 1)
            ety = ann(tg)%ty
            ekd = ann(tg)%kind
            yes = len(nm) > 0
        end function elem_target

        !> Value x as an element of an array of type ty and kind kd ('' if
        !> not possible).
        function converted(x, ty, kd) result(r)
            integer, value :: x, ty, kd
            character(:), allocatable :: r, kt
            r = ''
            if (x > size(ann)) return
            if (ann(x)%rank /= 0) return
            r = expr_text(x)
            if (ann(x)%ty == ty .and. ann(x)%kind == kd) return
            kt = kind_used(ty, kd)
            select case (ty)
            case (TT_REAL)
                if (nodes(x)%kind == N_INT) then
                    r = r//'.0'
                    if (len(kt) > 0) r = r//'_'//kt
                else if (ann(x)%ty == TT_INT .or. ann(x)%ty == TT_REAL .or. ann(x)%ty == TT_COMPLEX) then
                    r = 'real('//r
                    if (len(kt) > 0) r = r//', kind='//kt
                    r = r//')'
                else
                    r = ''
                end if
            case (TT_INT)
                if (ann(x)%ty == TT_INT .or. ann(x)%ty == TT_REAL .or. ann(x)%ty == TT_COMPLEX) then
                    r = 'int('//r
                    if (len(kt) > 0) r = r//', kind='//kt
                    r = r//')'
                else
                    r = ''
                end if
            case (TT_COMPLEX)
                if (ann(x)%ty == TT_INT .or. ann(x)%ty == TT_REAL .or. ann(x)%ty == TT_COMPLEX) then
                    r = 'cmplx('//r
                    if (len(kt) > 0) r = r//', kind='//kt
                    r = r//')'
                else
                    r = ''
                end if
            case (TT_LOGICAL)
                if (ann(x)%ty /= TT_LOGICAL) then
                    r = ''
                else
                    r = 'logical('//r
                    if (len(kt) > 0) r = r//', kind='//kt
                    r = r//')'
                end if
            case default
                r = ''
            end select
        end function converted

        !> Whether a comment line is between source lines a and b.
        logical function comment_between(a, b) result(yes)
            integer, value :: a, b
            integer :: r
            character(:), allocatable :: ln
            yes = .false.
            do r = a + 1, b - 1
                ln = trim(adjustl(source_line(r)))
                if (len(ln) == 0) cycle
                if (ln(1:1) == '!') then
                    yes = .true.
                    return
                end if
            end do
        end function comment_between

        !> Whether the unit being written puts name in an EQUIVALENCE.
        logical function in_equivalence(name) result(yes)
            character(*), intent(in) :: name
            integer :: z
            yes = .false.
            do z = 1, nkids(cur_u)
                if (nodes(kid(cur_u, z))%kind /= N_EQUIV) cycle
                if (mentions_name(kid(cur_u, z), name)) yes = .true.
            end do
        end function in_equivalence

        recursive logical function mentions_name(x, name) result(yes)
            integer, value :: x
            character(*), intent(in) :: name
            integer :: z
            yes = .false.
            if (x <= 0) return
            if (allocated(nodes(x)%name)) then
                if (nodes(x)%name == name) then
                    yes = .true.
                    return
                end if
            end if
            yes = mentions_name(nodes(x)%a, name) .or. mentions_name(nodes(x)%b, name) .or. &
                  mentions_name(nodes(x)%c, name) .or. mentions_name(nodes(x)%d, name)
            if (yes) return
            do z = 1, nkids(x)
                if (mentions_name(kid(x, z), name)) then
                    yes = .true.
                    return
                end if
            end do
        end function mentions_name
    end function element_run

    !> The objects and options of ALLOCATE st, a lower bound 1 left out
    !> (allocate (x(n)) for allocate (x(1:n))).
    function alloc_list(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        integer :: j
        s = ''
        do j = 1, nkids(st)
            if (j > 1) s = s//', '
            s = s//alloc_item(kid(st, j))
        end do
    end function alloc_list

    !> Object x of an ALLOCATE as written, x(1:n, 1:m) as x(n, m).
    function alloc_item(x) result(s)
        integer, value :: x
        character(:), allocatable :: s
        integer :: j, rg
        logical :: plain
        plain = nodes(x)%kind == N_CALL .and. nkids(x) > 0
        if (plain) then
            do j = 1, nkids(x)
                rg = kid(x, j)
                if (nodes(rg)%kind /= N_RANGE) cycle
                if (nodes(rg)%a == 0 .or. nodes(rg)%b == 0 .or. nodes(rg)%c /= 0 .or. nodes(rg)%ival == 1) then
                    plain = .false.
                else if (nodes(nodes(rg)%a)%kind /= N_INT) then
                    plain = .false.
                else if (nodes(nodes(rg)%a)%name /= '1') then
                    plain = .false.
                end if
            end do
        end if
        if (.not. plain) then
            s = expr_text(x)
            return
        end if
        s = renamed(nodes(x)%name)//'('
        do j = 1, nkids(x)
            rg = kid(x, j)
            if (j > 1) s = s//', '
            if (nodes(rg)%kind == N_RANGE) then
                s = s//expr_text(nodes(rg)%b)
            else
                s = s//expr_text(rg)
            end if
        end do
        s = s//')'
    end function alloc_item

    !> Statements k, k+1, ... (to at most) of p written as one statement:
    !> ALLOCATE statements as one ALLOCATE (DEALLOCATE as one DEALLOCATE),
    !> none with a type, STAT=, ERRMSG=, SOURCE= or MOLD=, and no object's
    !> bounds mentioning another of them (which one ALLOCATE does not
    !> allow); or WRITEs of an empty line ('' in format (a)) around a WRITE
    !> to the same unit with a constant format, as that WRITE with a / for
    !> each at the start or end of its format, where the format cannot
    !> revert (no parenthesized group; scalar items, no more than its data
    !> edit descriptors, and as many where a / goes at the end, so that the
    !> format reaches it). Not across a label something branches to or a
    !> comment, and on one line. Or successive IF constructs of one block
    !> and no ELSE that test the same condition, which none of their blocks
    !> can change (its names dummies nothing in the procedure changes,
    !> dummy_in; no reference but to intrinsics), as one IF construct of
    !> their blocks in order, with the comments between them (not where
    !> one has a name, a label something branches to, or a comment on its
    !> line). The index of the last statement written, or 0 (none).
    recursive integer function stmt_run(p, k, to) result(e)
        integer, value :: p, k, to
        integer :: j, st, kd, width, f, nb, na, w, ndata
        character(:), allocatable :: items, text, best, fmt, saved
        e = 0
        st = kid(p, k)
        kd = nodes(st)%kind
        width = JOIN_WIDTH - 4*min(depth, 10)
        if (labelled(st)) return
        if (len(comment_on(nodes(st)%line)) > 0) return
        if (st <= size(shared)) then
            if (shared(st)) return
        end if
        if (kd == N_IF) then
            if (.not. plain_if(st)) return
            if (.not. fixed_cond(nodes(kid(st, 1))%a)) return
            text = cond_text(nodes(kid(st, 1))%a)
            e = 0
            do j = k + 1, to
                w = kid(p, j)
                if (nodes(w)%kind /= N_IF) exit
                if (labelled(w)) exit
                if (len(comment_on(nodes(w)%line)) > 0) exit
                if (w <= size(shared)) then
                    if (shared(w)) exit
                end if
                if (.not. plain_if(w)) exit
                if (cond_text(nodes(kid(w, 1))%a) /= text) exit
                e = j
            end do
            if (e == 0) return
            call put_from(st, label_of(st)//'if ('//text//') then')
            do j = k, e
                w = kid(p, j)
                call emit_range_in(kid(w, 1), 1, nkids(kid(w, 1)))
            end do
            call put('end if')
            cmt_last = max(cmt_last, nodes(kid(p, e))%line)
            return
        end if
        if ((kd == N_ALLOCATE .or. kd == N_DEALLOCATE) .and. .not. keep_allocates) then
            if (.not. plain_alloc(st)) return
            items = ''
            best = ''
            do j = k, to
                st = kid(p, j)
                if (j > k) then
                    if (.not. joins(j)) exit
                    if (nodes(st)%kind /= kd) exit
                    if (.not. plain_alloc(st)) exit
                    if (depends(k, j)) exit
                    items = items//', '
                end if
                if (kd == N_ALLOCATE) then
                    items = items//alloc_list(st)
                    text = 'allocate ('//items//')'
                else
                    items = items//list_text(st)
                    text = 'deallocate ('//items//')'
                end if
                if (len(text) > width) exit
                if (j > k) then
                    best = text
                    e = j
                end if
            end do
            if (e == 0) return
            call comments_before(nodes(kid(p, k))%line)
            call put(best)
            cmt_last = max(cmt_last, nodes(kid(p, e))%line)
        else if (kd == N_PRINT .and. .not. keep_blank_writes) then
            ! (Empty lines before it, the WRITE w, empty lines after it.)
            nb = 0
            w = 0
            do j = k, to
                st = kid(p, j)
                if (j > k .and. .not. joins(j)) return
                if (nodes(st)%kind /= N_PRINT) return
                if (.not. same_unit(kid(p, k), st)) return
                if (.not. blank_write(st)) then
                    w = j
                    exit
                end if
                nb = nb + 1
            end do
            if (w == 0) return
            ndata = reversion_free(kid(p, w))
            if (ndata < 0) return
            na = 0
            if (ndata == nkids(kid(p, w))) then
                do j = w + 1, to
                    st = kid(p, j)
                    if (.not. joins(j)) exit
                    if (nodes(st)%kind /= N_PRINT) exit
                    if (.not. same_unit(kid(p, w), st)) exit
                    if (.not. blank_write(st)) exit
                    na = na + 1
                end do
            end if
            if (nb + na == 0) return
            st = kid(p, w)
            f = nodes(st)%a
            saved = nodes(f)%name
            fmt = trim(adjustl(saved))
            if (nb > 0) fmt = '('//repeat('/', nb)//','//fmt(2:)
            if (na > 0) fmt = fmt(1:len(fmt) - 1)//','//repeat('/', na)//')'
            ! (An empty format: (/) and the like, not (/,).)
            fmt = replace_all(replace_all(fmt, '(,', '('), ',)', ')')
            call set_name(f, fmt)
            call comments_before(nodes(kid(p, k))%line)
            call emit_stmt(st)
            call set_name(f, saved)
            e = w + na
            cmt_last = max(cmt_last, nodes(kid(p, e))%line)
        end if
    contains
        !> Whether x is an IF construct (not an IF statement) of one block,
        !> without a name.
        logical function plain_if(x) result(ok)
            integer, value :: x
            ok = .false.
            if (nodes(x)%ival == 1 .or. nkids(x) /= 1) return
            if (nodes(kid(x, 1))%a == 0) return
            if (allocated(nodes(x)%name)) then
                if (len(nodes(x)%name) > 0) return
            end if
            ok = .true.
        end function plain_if

        !> Whether expression x has a value nothing in the procedure being
        !> written can change: constants, dummies nothing changes
        !> (dummy_in), operations on them and references to intrinsics.
        recursive logical function fixed_cond(x) result(ok)
            integer, value :: x
            integer :: q
            ok = .false.
            if (x <= 0) return
            select case (nodes(x)%kind)
            case (N_INT, N_REAL, N_LOGIC, N_STR)
                ok = .true.
            case (N_NAME)
                if (.not. dummy_of(nodes(x)%name)) return
                ok = dummy_fixed(cur_u, nodes(x)%name)
            case (N_BINARY)
                if (nodes(x)%op == OP_DEFINED) return
                ok = fixed_cond(nodes(x)%a) .and. fixed_cond(nodes(x)%b)
            case (N_UNARY)
                if (nodes(x)%op == OP_DEFINED) return
                ok = fixed_cond(nodes(x)%a)
            case (N_CALL)
                if (x > size(ann)) return
                if (ann(x)%callee /= CALLEE_INTRINSIC) return
                do q = 1, nkids(x)
                    if (.not. fixed_cond(kid(x, q))) return
                end do
                ok = .true.
            end select
        end function fixed_cond

        !> Whether statement j of p may join those before it: no label
        !> something branches to, no comment on it or before it.
        logical function joins(j2) result(ok)
            integer, value :: j2
            integer :: s2
            ok = .false.
            s2 = kid(p, j2)
            if (labelled(s2)) return
            if (len(comment_on(nodes(s2)%line)) > 0) return
            if (comment_between(nodes(kid(p, j2 - 1))%line, nodes(s2)%line)) return
            if (s2 <= size(shared)) then
                if (shared(s2)) return
            end if
            ok = .true.
        end function joins

        !> Whether ALLOCATE or DEALLOCATE x has only objects (no type, no
        !> STAT= and the like).
        logical function plain_alloc(x) result(ok)
            integer, value :: x
            integer :: q
            ok = .false.
            if (nodes(x)%kind == N_ALLOCATE) then
                if (nodes(x)%op /= 0 .or. len(nodes(x)%name) > 0) return
            end if
            do q = 1, nkids(x)
                if (nodes(kid(x, q))%kind == N_KWARG) return
            end do
            ok = nkids(x) > 0
        end function plain_alloc

        !> Whether an object of statement j of p mentions one of statements
        !> k ... j-1 (in its bounds), or one of those one of statement j's.
        logical function depends(k2, j2) result(yes)
            integer, value :: k2, j2
            integer :: q, a, b
            yes = .false.
            do q = k2, j2 - 1
                do a = 1, nkids(kid(p, q))
                    do b = 1, nkids(kid(p, j2))
                        if (in_bounds(kid(kid(p, j2), b), designator_base(kid(kid(p, q), a))) .or. &
                            in_bounds(kid(kid(p, q), a), designator_base(kid(kid(p, j2), b)))) then
                            yes = .true.
                            return
                        end if
                    end do
                end do
            end do
        end function depends

        !> Whether object x of an ALLOCATE has name as its base or mentions
        !> it.
        logical function in_bounds(x, name) result(yes)
            integer, value :: x
            character(*), intent(in) :: name
            integer :: q
            yes = .false.
            if (len(name) == 0) return
            if (designator_base(x) == name) then
                yes = .true.
                return
            end if
            do q = 1, nkids(x)
                if (mentions(kid(x, q), name)) yes = .true.
            end do
            if (nodes(x)%kind == N_COMPONENT) yes = yes .or. mentions(nodes(x)%a, name)
        end function in_bounds

        !> Whether WRITE x writes an empty line: format (a) and the item ''
        !> or none; nothing but its unit and format.
        logical function blank_write(x) result(yes)
            integer, value :: x
            yes = .false.
            if (.not. plain_write(x)) return
            if (squeezed(nodes(nodes(x)%a)%name) /= '(a)') return
            if (nkids(x) == 0) then
                yes = .true.
            else if (nkids(x) == 1) then
                if (nodes(kid(x, 1))%kind == N_STR) yes = len(nodes(kid(x, 1))%name) == 0
            end if
        end function blank_write

        !> Whether WRITE or PRINT x is formatted with a constant format and
        !> has nothing but its unit and format.
        logical function plain_write(x) result(ok)
            integer, value :: x
            ok = .false.
            if (nodes(x)%c /= 0 .or. nodes(x)%d /= 0 .or. nodes(x)%op /= 0) return
            if (nodes(x)%name == 'unformatted') return
            if (nodes(x)%a == 0) return
            if (nodes(nodes(x)%a)%kind /= N_STR) return
            ok = .true.
        end function plain_write

        !> Whether statements x and y write to the same unit.
        logical function same_unit(x, y) result(same)
            integer, value :: x, y
            same = .false.
            if (nodes(x)%b == 0 .and. nodes(y)%b == 0) then
                same = .true.
            else if (nodes(x)%b /= 0 .and. nodes(y)%b /= 0) then
                same = expr_text(nodes(x)%b) == expr_text(nodes(y)%b)
            end if
        end function same_unit

        !> Format s in lower case, without blanks outside its strings.
        function squeezed(s) result(r)
            character(*), intent(in) :: s
            character(:), allocatable :: r
            integer :: q
            character :: qt
            r = ''
            qt = ' '
            do q = 1, len(s)
                if (qt /= ' ') then
                    r = r//s(q:q)
                    if (s(q:q) == qt) qt = ' '
                else if (s(q:q) == "'" .or. s(q:q) == '"') then
                    qt = s(q:q)
                    r = r//s(q:q)
                else if (s(q:q) /= ' ') then
                    r = r//lower(s(q:q))
                end if
            end do
        end function squeezed

        !> The number of data edit descriptors of WRITE x's format, if its
        !> items cannot make it start again (format reversion, which would
        !> repeat a / put at its start or end): a constant format with no
        !> parenthesized group, and scalar items, no more than its data edit
        !> descriptors; else -1.
        integer function reversion_free(x) result(ndata)
            integer, value :: x
            integer :: q, it
            character(:), allocatable :: s
            ndata = -1
            if (.not. plain_write(x)) return
            s = squeezed(nodes(nodes(x)%a)%name)
            if (len(s) < 2) return
            if (s(1:1) /= '(' .or. s(len(s):len(s)) /= ')') return
            do q = 1, nkids(x)
                it = kid(x, q)
                if (nodes(it)%kind == N_IMPLIED_DO) return
                if (it > size(ann)) return
                if (ann(it)%rank /= 0) return
            end do
            q = data_descriptors(s(2:len(s) - 1))
            if (q < nkids(x)) return
            ndata = q
        end function reversion_free

        !> The number of data edit descriptors in format items s (without
        !> its parentheses, squeezed), or -1 if it has a parenthesized group,
        !> a colon, or an item not understood.
        integer function data_descriptors(s) result(n)
            character(*), intent(in) :: s
            integer :: q, q0, rep
            character :: qt
            character(:), allocatable :: tok
            n = 0
            q = 1
            do while (q <= len(s))
                ! (One item: up to a comma or slash outside a string.)
                q0 = q
                qt = ' '
                do while (q <= len(s))
                    if (qt /= ' ') then
                        if (s(q:q) == qt) qt = ' '
                    else if (s(q:q) == "'" .or. s(q:q) == '"') then
                        qt = s(q:q)
                    else if (s(q:q) == ',' .or. s(q:q) == '/') then
                        exit
                    else if (s(q:q) == '(' .or. s(q:q) == ')' .or. s(q:q) == ':') then
                        n = -1
                        return
                    end if
                    q = q + 1
                end do
                tok = s(q0:q - 1)
                q = q + 1
                if (len(tok) == 0) cycle
                if (tok(1:1) == "'" .or. tok(1:1) == '"') cycle
                ! (A repeat count; a scale factor, 1p, before a descriptor.)
                rep = 0
                do while (len(tok) > 0)
                    if (index('0123456789', tok(1:1)) == 0) exit
                    rep = 10*rep + index('0123456789', tok(1:1)) - 1
                    tok = tok(2:)
                end do
                if (len(tok) > 0) then
                    if (tok(1:1) == 'p') then
                        rep = 0
                        tok = tok(2:)
                    end if
                end if
                if (len(tok) == 0) cycle
                if (rep == 0) rep = 1
                select case (tok(1:1))
                case ('a', 'b', 'd', 'e', 'f', 'g', 'i', 'l', 'o', 'z')
                    n = n + rep
                case ('x', 't', 's')
                case default
                    n = -1
                    return
                end select
            end do
        end function data_descriptors

        !> Whether a comment line is between source lines a and b.
        logical function comment_between(a, b) result(yes)
            integer, value :: a, b
            integer :: q
            character(:), allocatable :: ln
            yes = .false.
            do q = a + 1, b - 1
                ln = trim(adjustl(source_line(q)))
                if (len(ln) == 0) cycle
                if (ln(1:1) == '!') then
                    yes = .true.
                    return
                end if
            end do
        end function comment_between
    end function stmt_run

    !> The statements from from to to of p, written in order, restructured
    !> where a pattern of GO TOs allows (try_goto_patterns).
    recursive subroutine emit_range(p, from, to)
        integer, value :: p, from, to
        integer :: j, e
        j = from
        do while (j <= to)
            e = 0
            if (.not. keep_goto) e = try_goto_patterns(p, j, to)
            if (e == 0) e = element_run(p, j, to)
            if (e == 0) e = stmt_run(p, j, to)
            if (e > 0) then
                j = e + 1
            else
                call emit_stmt(kid(p, j))
                j = j + 1
            end if
        end do
    end subroutine emit_range

    !> The statements from from to to of p, one level deeper.
    recursive subroutine emit_range_in(p, from, to)
        integer, value :: p, from, to
        depth = depth + 1
        call emit_range(p, from, to)
        depth = depth - 1
    end subroutine emit_range_in

    !> The first line of a construct made from statement st: the comments
    !> before st, the line, and st's trailing comment.
    subroutine put_from(st, line)
        integer, value :: st
        character(*), intent(in) :: line
        integer :: at
        call comments_before(nodes(st)%line)
        at = len(out)
        call put(line)
        call trailing_comment(nodes(st)%line, at)
    end subroutine put_from

    !> A construct written in place of GO TOs starting at statement k of p
    !> (the statements up to to are p's being written): a loop made by a
    !> backward GO TO, an IF or SELECT CASE construct made from an arithmetic
    !> IF or computed GO TO and the blocks it branches to, or an IF
    !> construct from IF (c) GO TO around statements. The index of the last
    !> statement written, or 0 when none applies (nothing written).
    recursive integer function try_goto_patterns(p, k, to) result(e)
        integer, value :: p, k, to
        e = loop_pattern(p, k, to)
        if (e > 0) return
        e = dispatch_pattern(p, k, to)
        if (e > 0) return
        e = skip_pattern(p, k, to)
    end function try_goto_patterns

    !> L ... GO TO L, or L ... IF (c) GO TO L, with no branch into it from
    !> outside: a DO construct (DO WHILE when it starts with IF (c) GO TO
    !> the statement after it), the other GO TO L in it CYCLE and GO TO the
    !> statement after it EXIT, except inside a loop within it.
    recursive integer function loop_pattern(p, k, to) result(e)
        integer, value :: p, k, to
        integer :: s, l, j, m, i, x, u, c, g, cl, gl, f, fc, fg, xl
        logical :: cond, while_form
        e = 0
        s = kid(p, k)
        l = nodes(s)%label
        if (l <= 0 .or. l > size(first_ref)) return
        u = unit_of(p)
        if (.not. label_live(l, u)) return
        ! (The last GO TO back to it.)
        j = 0
        do m = to, k + 1, -1
            if (goto_label(kid(p, m)) == l .or. if_goto(kid(p, m), c, g) == l) then
                j = m
                exit
            end if
        end do
        if (j == 0) return
        cl = kid(p, j)
        cond = goto_label(cl) /= l
        gl = cl
        if (cond) then
            l = if_goto(cl, c, gl)
            if (hoisted(cl)) return
        end if
        if (label_live(nodes(cl)%label, u)) return
        ! Every reference to l a plain GO TO in it, not in a loop within it.
        i = first_ref(l)
        do while (i > 0)
            if (.not. ref_done(i) .and. (ref_unit(i) == u .or. ref_unit(i) == 0)) then
                if (.not. within(ref_node(i), p, k, j)) return
                if (goto_label(ref_node(i)) /= l) return
                if (ref_node(i) /= gl) then
                    if (in_inner_loop(ref_node(i), p)) return
                end if
            end if
            i = next_ref(i)
        end do
        if (.not. labels_closed(p, k + 1, j, k, j, u)) return
        ! (Not within a loop made around it whose CYCLE or EXIT it holds.)
        do i = 1, nref
            if (ref_node(i) > size(goto_as)) cycle
            if (goto_as(ref_node(i)) /= GOTO_CYCLE .and. goto_as(ref_node(i)) /= GOTO_EXIT) cycle
            ! (Those of a DO construct of its own, or named, are not.)
            if (goto_loop(ref_node(i)) > 0) then
                if (len(nodes(goto_loop(ref_node(i)))%name) > 0) cycle
                if (within(goto_loop(ref_node(i)), p, k, j)) cycle
            end if
            if (within(ref_node(i), p, k, j)) return
        end do
        ! The label after it, which GO TOs in it leave by.
        xl = 0
        if (j + 1 <= nkids(p)) xl = nodes(kid(p, j + 1))%label
        ! DO WHILE: IF (c) GO TO the statement after it, first.
        while_form = .false.
        f = k
        if (.not. cond .and. xl > 0) then
            if (nodes(s)%kind == N_CONTINUE .and. f + 1 < j) f = f + 1
            if (if_goto(kid(p, f), fc, fg) == xl .and. .not. hoisted(kid(p, f))) then
                while_form = f < j - 1 .and. (f == k .or. .not. label_live(nodes(kid(p, f))%label, u))
            end if
        end if
        ! Replaced: the GO TOs back (CYCLE) and out (EXIT).
        call replace_refs(gl, GOTO_DROPPED)
        i = first_ref(l)
        do while (i > 0)
            if (.not. ref_done(i) .and. (ref_unit(i) == u .or. ref_unit(i) == 0)) &
                call replace_refs(ref_node(i), GOTO_CYCLE)
            i = next_ref(i)
        end do
        if (while_form) call replace_refs(fg, GOTO_DROPPED)
        if (xl > 0 .and. xl <= size(first_ref)) then
            i = first_ref(xl)
            do while (i > 0)
                x = ref_node(i)
                if (.not. ref_done(i) .and. (ref_unit(i) == u .or. ref_unit(i) == 0)) then
                    if (within(x, p, k, j) .and. goto_label(x) == xl) then
                        if (.not. in_inner_loop(x, p)) call replace_refs(x, GOTO_EXIT)
                    end if
                end if
                i = next_ref(i)
            end do
        end if
        if (while_form) then
            call put_from(kid(p, f), 'do while ('//negated(fc)//')')
            call emit_range_in(p, k, f - 1)
            call emit_range_in(p, f + 1, j - 1)
        else
            call comments_before(nodes(s)%line)
            call put('do')
            call emit_range_in(p, k, j - 1)
            if (cond) then
                depth = depth + 1
                call put_from(cl, 'if ('//negated(c)//') exit')
                depth = depth - 1
            end if
        end if
        call put('end do')
        e = j
    end function loop_pattern

    !> An arithmetic IF or computed GO TO followed by the blocks it branches
    !> to, each ending with GO TO the statement after the last (or another
    !> GO TO, STOP or RETURN), none branched into from elsewhere: an IF or
    !> SELECT CASE construct, those GO TOs left out.
    recursive integer function dispatch_pattern(p, k, to) result(e)
        integer, value :: p, k, to
        integer :: d, n, j, q, m, u, jl, ex, ns, last_end, t
        integer, allocatable :: labs(:), starts(:), ends(:), slab(:)
        logical :: arith, temp, drop_end
        character(:), allocatable :: x, s, vals
        e = 0
        d = kid(p, k)
        arith = nodes(d)%kind == N_ARITH_IF
        if (.not. arith .and. .not. (nodes(d)%kind == N_GOTO .and. nodes(d)%op == 1)) return
        if (hoisted(d) .or. k + 1 > to) return
        u = unit_of(p)
        n = nkids(d)
        allocate (labs(n))
        do j = 1, n
            labs(j) = int(nodes(kid(d, j))%ival)
        end do
        ! The blocks: where each label is, in order (and for a computed GO
        ! TO, the statement after it, where an index out of range goes).
        allocate (starts(0), slab(0))
        do j = 1, n
            if (any(slab == labs(j))) cycle
            m = label_at(p, labs(j), k + 1, to)
            if (m == 0) return
            if (.not. only_from(labs(j), d, u)) return
            starts = [starts, m]
            slab = [slab, labs(j)]
        end do
        if (size(starts) < 2 .and. arith) return
        if (.not. any(starts == k + 1)) then
            if (arith) return
            starts = [starts, k + 1]
            slab = [slab, 0]
        end if
        call sort_starts()
        ns = size(starts)
        ! The join: the label of a GO TO ending a block, after the last.
        jl = 0
        ex = 0
        do q = 1, ns - 1
            m = kid(p, starts(q + 1) - 1)
            if (.not. transfers(m)) return
            t = goto_label(m)
            if (t > 0 .and. jl == 0) then
                ex = label_at(p, t, starts(ns) + 1, to)
                if (ex > 0) jl = t
            end if
        end do
        if (jl == 0) then
            ! (No join: the last block runs to a statement branched to.)
            ex = to + 1
            do m = starts(ns) + 1, to
                if (label_live(nodes(kid(p, m))%label, u)) then
                    ex = m
                    exit
                end if
            end do
        end if
        allocate (ends(ns))
        do q = 1, ns - 1
            ends(q) = starts(q + 1) - 1
        end do
        ends(ns) = ex - 1
        if (ends(ns) < starts(ns)) return
        do q = 1, ns
            if (.not. labels_closed(p, starts(q) + 1, ends(q), starts(q), ends(q), u)) return
            m = kid(p, ends(q))
            if (jl > 0 .and. goto_label(m) == jl) then
                if (label_live(nodes(m)%label, u)) return
            end if
        end do
        ! An arithmetic IF of a REAL: the block of l3 last, as ELSE (a NaN
        ! goes there).
        if (arith) then
            if (ann(nodes(d)%a)%ty /= TT_INT .and. slab(ns) /= labs(3)) return
        end if
        ! Replaced: the arithmetic IF or GO TO, and the GO TOs to the join.
        call replace_refs(d, GOTO_DROPPED)
        do q = 1, ns
            m = kid(p, ends(q))
            if (jl > 0 .and. goto_label(m) == jl) call replace_refs(m, GOTO_DROPPED)
        end do
        if (arith) then
            x = expr_text(nodes(d)%a)
            temp = ns == 3 .and. .not. plain_expr(nodes(d)%a)
            if (temp) then
                call put_from(d, label_of(d)//'block')
                depth = depth + 1
                call put(type_text(ann(d))//' :: sfort_aif')
                call put('sfort_aif = '//x)
                x = 'sfort_aif'
            end if
            do q = 1, ns
                last_end = block_end(q)
                if (q == ns) then
                    call put('else')
                else
                    s = x//arith_op(slab(q))//'0'
                    if (q == 1) then
                        if (temp) then
                            call put('if ('//s//') then')
                        else
                            call put_from(d, label_of(d)//'if ('//s//') then')
                        end if
                    else
                        call put('else if ('//s//') then')
                    end if
                end if
                call emit_range_in(p, starts(q), last_end)
            end do
            call put('end if')
            if (temp) then
                depth = depth - 1
                call put('end block')
            end if
        else
            call put_from(d, label_of(d)//'select case ('//expr_text(nodes(d)%a)//')')
            do q = 1, ns
                if (starts(q) == k + 1) then
                    call put('case default')
                else
                    vals = ''
                    do j = 1, n
                        if (labs(j) /= slab(q)) cycle
                        if (len(vals) > 0) vals = vals//', '
                        vals = vals//int_str(int(j, kind=i8))
                    end do
                    call put('case ('//vals//')')
                end if
                call emit_range_in(p, starts(q), block_end(q))
            end do
            call put('end select')
        end if
        e = ex - 1
    contains
        !> The last statement of block q written (not a GO TO to the join).
        integer function block_end(q) result(b)
            integer, value :: q
            b = ends(q)
            drop_end = jl > 0 .and. goto_label(kid(p, b)) == jl
            if (drop_end) b = b - 1
        end function block_end

        !> The relation of the arithmetic IF's expression to 0 that takes it
        !> to label l.
        function arith_op(l) result(r)
            integer, value :: l
            character(:), allocatable :: r
            logical :: lt, eq, gt
            lt = labs(1) == l
            eq = labs(2) == l
            gt = labs(3) == l
            if (lt .and. eq) then
                r = ' <= '
            else if (lt .and. gt) then
                r = ' /= '
            else if (eq .and. gt) then
                r = ' >= '
            else if (lt) then
                r = ' < '
            else if (eq) then
                r = ' == '
            else
                r = ' > '
            end if
        end function arith_op

        subroutine sort_starts()
            integer :: a, b, t1, t2
            do a = 2, size(starts)
                t1 = starts(a)
                t2 = slab(a)
                b = a - 1
                do while (b >= 1)
                    if (starts(b) <= t1) exit
                    starts(b + 1) = starts(b)
                    slab(b + 1) = slab(b)
                    b = b - 1
                end do
                starts(b + 1) = t1
                slab(b + 1) = t2
            end do
        end subroutine sort_starts
    end function dispatch_pattern

    !> IF (c) GO TO l with l after statements that nothing branches into:
    !> IF (.NOT. c) THEN those END IF; and when they end with GO TO m past
    !> more statements that start at l, those its ELSE block.
    recursive integer function skip_pattern(p, k, to) result(e)
        integer, value :: p, k, to
        integer :: s, l, c, g, j, u, ml, m2, gm, at
        logical :: with_else
        e = 0
        s = kid(p, k)
        l = if_goto(s, c, g)
        if (l == 0 .or. hoisted(s)) return
        j = label_at(p, l, k + 1, to)
        if (j <= k + 1) return
        u = unit_of(p)
        if (.not. labels_closed(p, k + 1, j - 1, k + 1, j - 1, u)) return
        ! With ELSE: the block before l ends with GO TO m, m after l.
        with_else = .false.
        gm = kid(p, j - 1)
        ml = goto_label(gm)
        m2 = 0
        if (ml > 0 .and. j - 2 >= k + 1) then
            m2 = label_at(p, ml, j + 1, to)
            ! (Or GO TO where the statements being written go next.)
            if (m2 == 0 .and. ml == flow_next_label(p, to)) m2 = to + 1
            if (m2 > 0) then
                with_else = only_from(l, g, u) .and. .not. label_live(nodes(gm)%label, u) .and. &
                            labels_closed(p, j + 1, m2 - 1, j, m2 - 1, u)
            end if
        end if
        call replace_refs(g, GOTO_DROPPED)
        ! (Where the IF line starts, for collapse_if.)
        at = len(out) + 1
        call put_from(s, label_of(s)//'if ('//negated(c)//') then')
        at = max(at, index(out(1:len(out) - 1), achar(10), back=.true.) + 1)
        if (with_else) then
            call replace_refs(gm, GOTO_DROPPED)
            call emit_range_in(p, k + 1, j - 2)
            call put('else')
            call emit_range_in(p, j, m2 - 1)
            e = m2 - 1
        else
            call emit_range_in(p, k + 1, j - 1)
            e = j - 1
            if (collapse_if(at)) return
        end if
        call put('end if')
    end function skip_pattern

    ! ------------------------------------------------------------------ statements
    !> Statement st, with the comments of the source before it and the
    !> trailing comment of its line.
    recursive subroutine emit_stmt(st)
        integer, value :: st
        integer :: at
        ! (Output folded into an ERROR STOP.)
        if (allocated(dropped)) then
            if (st <= size(dropped)) then
                if (dropped(st)) return
            end if
        end if
        if (nodes(st)%line <= 0) then
            call emit_stmt_text(st)
            return
        end if
        if (st <= size(shared)) then
            if (shared(st)) then
                ! (Its comments with the first copy only.)
                if (copy_written(st)) then
                    call emit_stmt_text(st)
                    return
                end if
                copy_written(st) = .true.
            end if
        end if
        call comments_before(nodes(st)%line)
        at = len(out)
        ! (A declaration with a comment on its line: not joined to the one
        ! before, put.)
        no_join = len(comment_on(nodes(st)%line)) > 0
        call emit_stmt_text(st)
        no_join = .false.
        call trailing_comment(nodes(st)%line, at)
    end subroutine emit_stmt

    !> The comment that ends source line k, after its code ('' for none).
    function comment_on(k) result(c)
        integer, value :: k
        character(:), allocatable :: c, s
        character :: q
        integer :: i
        c = ''
        if (k <= 0) return
        s = source_line(k)
        q = ' '
        do i = 1, len(s)
            if (q == ' ') then
                if (s(i:i) == "'" .or. s(i:i) == '"') then
                    q = s(i:i)
                else if (s(i:i) == '!') then
                    if (len_trim(s(1:i - 1)) > 0) c = trim(s(i:))
                    return
                end if
            else if (s(i:i) == q) then
                q = ' '
            end if
        end do
    end function comment_on

    !> Whether comment line t (trimmed) says nothing: only "!", or, unless
    !> keep_rules, no letter or digit (!------, !****). Not a directive.
    logical function rule_comment(t)
        character(*), intent(in) :: t
        rule_comment = .false.
        if (len(t) == 0) return
        if (t(1:1) /= '!') return
        if (verify(t, '!') == 0) then
            rule_comment = .true.
        else if (.not. keep_rules) then
            if (len(t) > 1) then
                if (t(2:2) == '$') return
            end if
            rule_comment = scan(t, 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789') == 0
        end if
    end function rule_comment

    !> The comment lines of the source after those written, up to line k
    !> (not included), indented as the code: whole-line comments, and
    !> directives (!$omp ...) as written.
    subroutine comments_before(k)
        integer, value :: k
        integer :: q, r
        character(:), allocatable :: t, nx
        logical :: prev_text
        if (k <= 0) return
        call follow_moves(k)
        prev_text = .false.
        do q = cmt_last + 1, k - 1
            if (in_waiting_move(q)) cycle
            if (q <= size(cmt_done)) then
                if (cmt_done(q)) cycle
                cmt_done(q) = .true.
            end if
            t = trim(adjustl(source_line(q)))
            if (len(t) == 0) cycle
            if (t(1:1) /= '!') cycle
            if (no_comments .and. .not. directive_comment(t)) cycle
            ! (A line of only "!", as an F77 "C" line, or with no letter or
            ! digit, as !-------: a blank line between two paragraphs of
            ! comments, else nothing.)
            if (rule_comment(t)) then
                if (.not. prev_text) cycle
                nx = ''
                do r = q + 1, k - 1
                    nx = trim(adjustl(source_line(r)))
                    if (len(nx) == 0) exit
                    if (.not. rule_comment(nx)) exit
                end do
                if (len(nx) == 0) cycle
                if (nx(1:1) /= '!' .or. rule_comment(nx)) cycle
                out = out//achar(10)
                prev_text = .false.
                cycle
            end if
            call put_comment(t)
            prev_text = .true.
        end do
        cmt_last = max(cmt_last, k - 1)
    end subroutine comments_before

    !> Before the comments of source line k: the moved blocks (move_blocks)
    !> being written that k is past ended, their comments' place (cmt_last)
    !> back to that of the statement they were written at; and the one k is
    !> the first statement written of begun, its comments from its start.
    subroutine follow_moves(k)
        integer, value :: k
        integer :: m, best
        do while (nmv_stack > 0)
            m = mv_stack(nmv_stack)
            if (k >= mv_lo(m) .and. k <= mv_hi(m)) exit
            cmt_last = mv_saved(nmv_stack)
            nmv_stack = nmv_stack - 1
        end do
        ! (The innermost: a block moved out of another is in its lines.)
        best = 0
        do m = 1, nmv
            if (mv_entered(m) .or. k < mv_lo(m) .or. k > mv_hi(m)) cycle
            if (best > 0) then
                if (mv_hi(m) - mv_lo(m) >= mv_hi(best) - mv_lo(best)) cycle
            end if
            best = m
        end do
        if (best == 0) return
        mv_entered(best) = .true.
        if (nmv_stack == size(mv_stack)) then
            mv_stack = [mv_stack, mv_stack]
            mv_saved = [mv_saved, mv_saved]
        end if
        nmv_stack = nmv_stack + 1
        mv_stack(nmv_stack) = best
        mv_saved(nmv_stack) = cmt_last
        cmt_last = mv_lo(best) - 1
    end subroutine follow_moves

    !> Whether source line q is in a moved block not being written, whose
    !> comments are written with it.
    logical function in_waiting_move(q) result(yes)
        integer, value :: q
        integer :: m
        yes = .false.
        do m = 1, nmv
            if (q < mv_lo(m) .or. q > mv_hi(m)) cycle
            if (any(mv_stack(1:nmv_stack) == m)) cycle
            yes = .true.
            return
        end do
    end function in_waiting_move

    !> The comment at the end of source line k (code, then "! text"), at the
    !> end of the first line written since position at of the output (on a
    !> line of its own before it when that line would be too long).
    subroutine trailing_comment(k, at)
        integer, value :: k, at
        character(:), allocatable :: s, c
        character :: q
        integer :: i, nl
        if (k <= 0 .or. k == trail_line) return
        trail_line = k
        cmt_last = max(cmt_last, k)
        s = source_line(k)
        q = ' '
        c = ''
        do i = 1, len(s)
            if (q == ' ') then
                if (s(i:i) == "'" .or. s(i:i) == '"') then
                    q = s(i:i)
                else if (s(i:i) == '!') then
                    c = trim(s(i:))
                    exit
                end if
            else if (s(i:i) == q) then
                q = ' '
            end if
        end do
        if (len(c) == 0) return
        if (no_comments .and. .not. directive_comment(c)) return
        if (len_trim(s(1:i - 1)) == 0) return
        if (at >= len(out)) return
        nl = index(out(at + 1:), achar(10))
        if (nl == 0) return
        cap_next = .true.
        c = cased(c)
        if (nl - 1 + 2 + len(c) <= 132) then
            out = out(1:at + nl - 1)//'  '//c//out(at + nl:)
        else
            out = out(1:at)//repeat(' ', 4*depth)//c//achar(10)//out(at + 1:)
        end if
    end subroutine trailing_comment

    !> The Fortran backend: statement st written as Fortran source (with its
    !> label and construct name), recursing into the blocks of constructs.
    recursive subroutine emit_stmt_text(st)
        integer, value :: st
        character(:), allocatable :: s, lb, cn
        integer :: j, arm
        logical :: enum_sel
        lb = label_of(st)
        cn = ''
        if (len(nodes(st)%name) > 0) cn = nodes(st)%name//': '
        select case (nodes(st)%kind)
        case (N_IMPLICIT_NONE)
            ! (IMPLICIT type (letters): every name is declared instead.)
            if (iand(int(nodes(st)%ival), IMPLICIT_MAP) /= 0) return
            ! (In a procedure of the module of procedures, the module's.)
            if (cur_u == pm_member .and. pm_member /= 0) return
            ! (Plain IMPLICIT NONE is IMPLICIT NONE (TYPE): written as
            ! the backend writes its own.)
            s = inone(cur_u)
            if (nodes(st)%ival == int(IMPLICIT_NONE_EXTERNAL, kind=i8)) s = 'implicit none (external)'
            if (nodes(st)%ival == int(IMPLICIT_NONE_TYPE + IMPLICIT_NONE_EXTERNAL, kind=i8)) &
                s = 'implicit none (type, external)'
            call put(lb//s)
        case (N_USE)
            call put(lb//use_text(st))
        case (N_ATTR)
            ! (INTRINSIC, the only one kept.)
            s = 'intrinsic :: '
            do j = 1, nkids(st)
                if (j > 1) s = s//', '
                s = s//nodes(kid(st, j))%name
            end do
            call put(lb//s)
        case (N_ACCESS)
            s = merge('private', 'public ', nodes(st)%ival == 1)
            s = trim(s)
            if (nkids(st) > 0) then
                ! (Nothing left when it named only types with no instances.)
                if (len(names_text(st, .false.)) == 0) return
                s = s//' :: '//names_text(st, .false.)
            end if
            call put(lb//s)
        case (N_DECL)
            block
                !> The dummies given INTENT(IN), INTENT(OUT) and INTENT(INOUT)
                !> (inferred_intent), each group on its own.
                logical :: inm(nkids(st)), omit(nkids(st)), outm(nkids(st))
                integer :: q, how(nkids(st))
                how = [(in_dummy(st, j), j=1, nkids(st))]
                inm = how == 1
                outm = how == 2
                if (any(inm)) call put(lb//decl_text(st, omit=.not. inm, add_intent=', intent(in)'))
                if (any(outm)) call put(lb//decl_text(st, omit=.not. outm, add_intent=', intent(out)'))
                outm = how == 3
                if (any(outm)) call put(lb//decl_text(st, omit=.not. outm, add_intent=', intent(inout)'))
                inm = how /= 0
                if (all(inm)) return
                if (any([(is_alias(nodes(kid(st, j))%name) .or. common_decl(kid(st, j)) .or. &
                          pm_ref(cur_u, nodes(kid(st, j))%name), j=1, nkids(st))])) then
                    ! (Aliases written as associate names are not declared, nor
                    ! objects of COMMON blocks written as modules, nor the
                    ! procedures of the module of external procedures.)
                    omit = [(is_alias(nodes(kid(st, j))%name) .or. common_decl(kid(st, j)) .or. &
                             pm_ref(cur_u, nodes(kid(st, j))%name) .or. inm(j), j=1, nkids(st))]
                    if (.not. all(omit)) call put(lb//decl_text(st, omit=omit))
                else if (has_value_array(st)) then
                    do j = 1, nkids(st)
                        if (.not. inm(j)) call put(lb//decl_text(st, j))
                    end do
                else if (any([(dinit_of(st, nodes(kid(st, j))%name) > 0, j=1, nkids(st))])) then
                    ! (Those DATA initializes: each with its value, on its own.)
                    omit = [(dinit_of(st, nodes(kid(st, j))%name) > 0 .or. inm(j), j=1, nkids(st))]
                    if (.not. all(omit)) call put(lb//decl_text(st, omit=omit))
                    do j = 1, nkids(st)
                        if (inm(j)) cycle
                        q = dinit_of(st, nodes(kid(st, j))%name)
                        if (q > 0) call put(initialized(decl_text(st, j), q))
                    end do
                else if (any(inm)) then
                    call put(lb//decl_text(st, omit=inm))
                else
                    call put(lb//decl_text(st))
                end if
            end block
        case (N_ENUM_TYPE)
            ! (Declared in its module; here only its accessibility.)
            if (in_module) then
                if (nodes(st)%ival == 1) call put('private :: '//nodes(st)%name)
                if (nodes(st)%ival == 2) call put('public :: '//nodes(st)%name)
                if (.not. enum_public_done) then
                    call put('public :: int, huge, next, previous, operator(==), operator(/=), operator(<), '// &
                             'operator(<=), operator(>), operator(>=)')
                    enum_public_done = .true.
                end if
            end if
        case (N_TYPEDEF)
            call emit_typedef(st)
        case (N_ASSIGN)
            ! (One that gives a named constant its value, lead_constants.)
            if (allocated(dsets)) then
                if (any(dsets == st)) return
            end if
            call emit_copies(st, lb)
            call emit_hoists(st, lb)
            if (cond_assigned(st)) then
                ! (Assigned in each branch, by emit_hoists.)
                continue
            else if (has_moves(nodes(st)%b)) then
                call emit_moves(st, lb)
            else
                call put(lb//expr_text(nodes(st)%a)//' = '//expr_text(nodes(st)%b))
            end if
        case (N_IF)
            if (nodes(st)%ival == 1 .or. one_line_if(st)) then
                call emit_logical_if(st, lb)
                return
            end if
            if (select_chain(st, lb, cn)) return
            do j = 1, nkids(st)
                arm = kid(st, j)
                if (j == 1) then
                    call put(lb//cn//'if ('//cond_text(nodes(arm)%a)//') then')
                else if (nodes(arm)%a /= 0) then
                    call put('else if ('//cond_text(nodes(arm)%a)//') then'//end_name(st))
                else
                    call put('else'//end_name(st))
                end if
                call emit_block(arm)
            end do
            call put('end if'//end_name(st))
        case (N_WHERE)
            do j = 1, nkids(st)
                arm = kid(st, j)
                if (j == 1) then
                    call put(lb//'where ('//expr_text(nodes(arm)%a)//')')
                else if (nodes(arm)%a /= 0) then
                    call put('elsewhere ('//expr_text(nodes(arm)%a)//')')
                else
                    call put('elsewhere')
                end if
                call emit_block(arm)
            end do
            call put('end where')
        case (N_DO)
            s = lb//cn//'do '//expr_text(nodes(st)%a)//' = '//expr_text(nodes(st)%b)//', '//expr_text(nodes(st)%c)
            if (nodes(st)%d /= 0) s = s//', '//expr_text(nodes(st)%d)
            call put(s)
            call emit_block(st)
            call put('end do'//end_name(st))
        case (N_DO_WHILE)
            call put(lb//cn//'do while ('//cond_text(nodes(st)%a)//')')
            call emit_block(st)
            call put('end do'//end_name(st))
        case (N_DO_FOREVER)
            call put(lb//cn//'do')
            call emit_block(st)
            call put('end do'//end_name(st))
        case (N_EXIT)
            call put(lb//'exit'//end_name(st))
        case (N_CYCLE)
            call put(lb//'cycle'//end_name(st))
        case (N_CONTINUE)
            ! (Not one whose label nothing branches to, such as a DO's end.)
            if (nodes(st)%label /= 0 .and. len(lb) == 0) return
            call put(lb//'continue')
        case (N_RETURN)
            ! (In the main program, where the standard has no RETURN, which
            ! gfortran takes as ending the program: STOP.)
            if (cur_u > 0) then
                if (nodes(cur_u)%kind == N_PROGRAM) then
                    call put(lb//'stop')
                    return
                end if
            end if
            call put(lb//'return')
        case (N_STOP)
            if (nodes(st)%ival == 2) then
                s = 'pause'
            else
                s = merge('error stop', 'stop      ', nodes(st)%ival == 1)
                s = trim(s)
            end if
            if (allocated(stop_msg)) then
                if (st <= size(stop_msg)) then
                    if (allocated(stop_msg(st)%s)) then
                        ! (A folded message, in place of the code: a line
                        ! for each of its lines.)
                        block
                            character(:), allocatable :: rest
                            integer :: q
                            rest = stop_msg(st)%s
                            q = index(rest, achar(10))
                            do while (q > 0)
                                call put(lb//s//' '//rest(1:q - 1)//'//new_line(''a'')// &')
                                s = '   '
                                lb = ''
                                rest = rest(q + 1:)
                                q = index(rest, achar(10))
                            end do
                            call put(lb//s//' '//rest)
                        end block
                        return
                    end if
                end if
            end if
            if (nodes(st)%a /= 0) s = s//' '//expr_text(nodes(st)%a)
            if (nodes(st)%b /= 0) s = s//', quiet='//expr_text(nodes(st)%b)
            call put(lb//s)
        case (N_PRINT)
            call emit_copies(st, lb)
            call emit_hoists(st, lb)
            if (ann(st)%at_lower) then
                do j = 1, nkids(st)
                    if (at_no(kid(st, j)) <= 0) cycle
                    call put('sfort_items'//int_str(int(at_no(kid(st, j)), kind=i8))//' = pack('// &
                             expr_text(kid(st, j))//', .true.)')
                end do
            end if
            call put(lb//write_text(st))
        case (N_READ)
            call put(lb//read_text(st))
        case (N_CALL_STMT)
            call emit_copies(st, lb)
            call emit_hoists(st, lb)
            block
                integer, allocatable :: vals(:)
                type(str_t), allocatable :: kws(:)
                integer :: q, cn_node
                character(:), allocatable :: clb
                allocate (vals(nkids(st)), kws(nkids(st)))
                clb = lb
                do q = 1, nkids(st)
                    kws(q)%s = ''
                    vals(q) = kid(st, q)
                    if (nodes(vals(q))%kind == N_KWARG) then
                        kws(q)%s = nodes(vals(q))%name
                        vals(q) = nodes(vals(q))%a
                    end if
                    ! (Passed in a copy, assigned first: copy_no.)
                    if (vals(q) > 0 .and. vals(q) <= size(copy_no)) then
                        if (copy_no(vals(q)) > 0) then
                            call put(clb//'sfort_copy'//int_str(int(copy_no(vals(q)), kind=i8))//' = '// &
                                     copy_value(vals(q)))
                            clb = ''
                            cn_node = new_node(N_NAME, nodes(st)%line, nodes(st)%col)
                            nodes(cn_node)%name = 'sfort_copy'//int_str(int(copy_no(vals(q)), kind=i8))
                            vals(q) = cn_node
                        end if
                    end if
                end do
                ! (Arguments given by position to OPTIONAL dummies, and those
                ! after, with their keywords.)
                block
                    type(why_t), allocatable :: okw(:)
                    integer :: oat
                    call optional_keywords(st, okw, oat)
                    if (oat > 0) then
                        do q = 1, nkids(st)
                            if (len(kws(q)%s) == 0) kws(q)%s = okw(q)%s
                        end do
                    end if
                end block
                if (ann(st)%helper) then
                    call emit_call('sfort_tokenize', kws, vals, clb)
                else if (any_zarg(vals)) then
                    call emit_zarg_call(called_name(st), kws, vals, clb)
                else
                    call emit_call(called_name(st), kws, vals, clb)
                end if
            end block
        case (N_SELECT)
            enum_sel = enum_count(ann(nodes(st)%a)) > 0
            if (enum_sel) then
                call put(lb//cn//'select case (int('//expr_text(nodes(st)%a)//'))')
            else
                call put(lb//cn//'select case ('//expr_text(nodes(st)%a)//')')
            end if
            do j = 1, nkids(st)
                arm = kid(st, j)
                if (nodes(arm)%ival == 1) then
                    call put('case default'//end_name(st))
                else if (enum_sel) then
                    call put('case ('//ordinals_text(nodes(arm)%a)//')'//end_name(st))
                else
                    call put('case ('//list_text(nodes(arm)%a)//')'//end_name(st))
                end if
                call emit_block(arm)
            end do
            call put('end select'//end_name(st))
        case (N_ALLOCATE)
            s = ''
            if (nodes(st)%op /= 0 .and. nodes(st)%op /= BASE_DERIVED) then
                s = type_spec(nodes(st)%op, nodes(st)%a, nodes(st)%b, 0, '')//' :: '
            else if (len(nodes(st)%name) > 0) then
                s = nodes(st)%name//' :: '
            end if
            call put(lb//'allocate ('//s//alloc_list(st)//')')
        case (N_DEALLOCATE)
            call put(lb//'deallocate ('//list_text(st)//')')
        case (N_GOTO)
            ! (GO TO where it goes next anyway: left out.)
            if (.not. keep_goto .and. st <= size(up)) then
                if (goto_as(st) == GOTO_KEPT .and. goto_label(st) > 0) then
                    if (goto_label(st) == flow_next_label(up(st), pos(st))) call replace_refs(st, GOTO_DROPPED)
                end if
            end if
            if (st <= size(goto_as)) then
                select case (goto_as(st))
                case (GOTO_DROPPED)
                    return
                case (GOTO_CYCLE)
                    call put(lb//'cycle'//loop_name(st))
                    return
                case (GOTO_EXIT)
                    call put(lb//'exit'//loop_name(st))
                    return
                end select
            end if
            if (nodes(st)%op == 1) then
                s = 'go to ('
                do j = 1, nkids(st)
                    if (j > 1) s = s//', '
                    s = s//int_str(nodes(kid(st, j))%ival)
                end do
                call put(lb//s//'), '//expr_text(nodes(st)%a))
            else
                call put(lb//'go to '//int_str(nodes(st)%ival))
            end if
        case (N_ARITH_IF)
            ! IF (e) l1, l2, l3: e once, in a temporary, then the branch.
            call put(lb//'block')
            depth = depth + 1
            call put(type_text(ann(st))//' :: sfort_aif')
            call put('sfort_aif = '//expr_text(nodes(st)%a))
            call put('if (sfort_aif < 0) then')
            call put('    go to '//int_str(nodes(kid(st, 1))%ival))
            call put('else if (sfort_aif == 0) then')
            call put('    go to '//int_str(nodes(kid(st, 2))%ival))
            call put('else')
            call put('    go to '//int_str(nodes(kid(st, 3))%ival))
            call put('end if')
            depth = depth - 1
            call put('end block')
        case (N_IOCTL)
            call put(lb//nodes(st)%name//' ('//list_text(st)//')')
        case (N_NAMELIST)
            s = 'namelist'
            do j = 1, nkids(st)
                s = s//' /'//nodes(kid(st, j))%name//'/ '//list_text(kid(st, j))
            end do
            call put(lb//s)
        case (N_PTR_ASSIGN)
            call put(lb//expr_text(nodes(st)%a)//' => '//expr_text(nodes(st)%b))
        case (N_NULLIFY)
            call put(lb//'nullify ('//list_text(st)//')')
        case (N_INTERFACE)
            ! (Left out, or without the specifics left out: prune_units.)
            if (allocated(replaced)) then
                if (replaced(st)) then
                    call put_comment('! sfort: interface '//nodes(st)%name// &
                                     ' omitted, references are to its specific procedures (--specifics)')
                    return
                end if
            end if
            if (allocated(pruned)) then
                if (pruned(st)) then
                    call note_omitted(nodes(st)%name)
                    return
                end if
            end if
            call put(lb//'interface '//nodes(st)%name)
            depth = depth + 1
            s = 'module procedure '
            arm = 0
            do j = 1, nkids(st)
                if (is_pruned_name(nodes(kid(st, j))%name)) cycle
                if (arm > 0) s = s//', '
                arm = arm + 1
                s = s//nodes(kid(st, j))%name
            end do
            call put(s)
            depth = depth - 1
            call put('end interface')
        case (N_COMMON)
            s = 'common '
            do j = 1, nkids(st)
                ! (Not the blocks written as modules.)
                if (kid(st, j) <= size(cm_of)) then
                    if (cm_of(kid(st, j)) > 0) cycle
                end if
                s = s//'/'//nodes(kid(st, j))%name//'/ '//list_text(kid(st, j))//' '
            end do
            if (s /= 'common ') call put(lb//trim(s))
        case (N_EQUIV)
            s = ''
            do j = 1, nkids(st)
                if (allocated(alias_group)) then
                    if (any(alias_group == kid(st, j))) cycle
                end if
                if (len(s) > 0) s = s//', '
                s = s//'('//list_text(kid(st, j))//')'
            end do
            if (len(s) > 0) call put(lb//'equivalence '//s)
        case (N_DATA)
            ! (Not the sets whose variables have their values as initializers.)
            s = ''
            do j = 1, nkids(st)
                arm = kid(st, j)
                if (allocated(dsets)) then
                    if (any(dsets == arm)) cycle
                end if
                if (len(s) > 0) s = s//', '
                s = s//list_text(nodes(arm)%a)//' /'//data_values(nodes(arm)%b)//'/'
            end do
            if (len(s) > 0) call put(lb//'data '//s)
        case (N_BLOCK)
            call put(lb//cn//'block')
            call emit_block(st)
            call put('end block'//end_name(st))
        case (N_DO_CONCURRENT)
            call put(lb//cn//'do concurrent ('//header_text(st)//')'//locality_text(nodes(st)%c))
            call emit_block(st)
            call put('end do'//end_name(st))
        case (N_FORALL)
            call put(lb//cn//'forall ('//header_text(st)//')')
            call emit_block(st)
            call put('end forall'//end_name(st))
        case default
            ! (The typing pass rejects units with other statements.)
            call put('! sfort: internal error: statement kind '//int_str(int(nodes(st)%kind, kind=i8)))
        end select
    end subroutine emit_stmt_text

    recursive function data_values(v) result(s)
        integer, value :: v
        character(:), allocatable :: s
        integer :: j, k
        s = ''
        do j = 1, nkids(v)
            k = kid(v, j)
            if (j > 1) s = s//', '
            if (nodes(k)%kind == N_KWARG) then
                s = s//expr_text(nodes(k)%a)//'*'//expr_text(nodes(k)%b)
            else
                s = s//expr_text(k)
            end if
        end do
    end function data_values

    !> The header of DO CONCURRENT or FORALL: [type ::] indices [, mask].
    recursive function header_text(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        integer :: h, j, sp
        h = nodes(st)%a
        s = ''
        if (nodes(h)%ival == 1) then
            s = 'integer'
            if (nodes(h)%b /= 0) s = s//'('//expr_text(nodes(h)%b)//')'
            s = s//' :: '
        end if
        do j = 1, nkids(h)
            sp = kid(h, j)
            if (j > 1) s = s//', '
            s = s//nodes(sp)%name//' = '//expr_text(nodes(sp)%a)//':'//expr_text(nodes(sp)%b)
            if (nodes(sp)%c /= 0) s = s//':'//expr_text(nodes(sp)%c)
        end do
        if (nodes(st)%b /= 0) s = s//', '//expr_text(nodes(st)%b)
    end function header_text

    !> The locality specifiers of DO CONCURRENT, one per variable.
    function locality_text(loc) result(s)
        integer, value :: loc
        character(:), allocatable :: s
        integer :: j, k
        s = ''
        if (loc == 0) return
        do j = 1, nkids(loc)
            k = kid(loc, j)
            select case (int(nodes(k)%ival))
            case (LOC_LOCAL); s = s//' local('//nodes(k)%name//')'
            case (LOC_LOCAL_INIT); s = s//' local_init('//nodes(k)%name//')'
            case (LOC_SHARED); s = s//' shared('//nodes(k)%name//')'
            case (LOC_REDUCE); s = s//' reduce('//reduce_op(nodes(k)%op)//': '//nodes(k)%name//')'
            end select
        end do
        if (nodes(loc)%ival == 1) s = s//' default(none)'
    end function locality_text

    function reduce_op(op) result(s)
        integer, value :: op
        character(:), allocatable :: s
        select case (op)
        case (OP_ADD); s = '+'
        case (OP_MUL); s = '*'
        case (OP_AND); s = '.and.'
        case (OP_OR); s = '.or.'
        case (OP_EQV); s = '.eqv.'
        case (OP_NEQV); s = '.neqv.'
        case (RED_MAX); s = 'max'
        case (RED_MIN); s = 'min'
        case (RED_IAND); s = 'iand'
        case (RED_IOR); s = 'ior'
        case (RED_IEOR); s = 'ieor'
        case default; s = '?'
        end select
    end function reduce_op

    !> A logical IF (with label lb): IF (c) statement as in the source when
    !> its statement is written as one line, else (temporaries before it, or
    !> continuation lines) an IF construct.
    !> Whether IF construct st may be written as an IF statement
    !> (unless `--keep-if-constructs`): unnamed, with no ELSE IF or ELSE (emit_logical_if
    !> keeps the construct unless its body is written as one statement that
    !> an IF statement may hold, one_line_body).
    logical function one_line_if(st) result(yes)
        integer, value :: st
        integer :: arm
        yes = .false.
        if (.not. one_line_ifs) return
        if (nkids(st) /= 1) return
        if (allocated(nodes(st)%name)) then
            if (len(nodes(st)%name) > 0) return
        end if
        arm = kid(st, 1)
        yes = nodes(arm)%a /= 0
    end function one_line_if

    !> Whether text, the body of an IF construct as written, is one line an
    !> IF statement may hold: not a comment, continued, labelled, another
    !> IF statement, or the start or end of a construct.
    logical function one_line_body(text) result(ok)
        character(*), intent(in) :: text
        character(:), allocatable :: body
        integer :: nl
        ok = .false.
        nl = index(text, achar(10))
        if (nl /= len(text) .or. nl < 2) return
        body = trim(adjustl(text(1:nl - 1)))
        if (len(body) == 0) return
        if (body(1:1) == '!' .or. body(len(body):len(body)) == '&') return
        if (verify(body(1:1), '0123456789') == 0) return
        if (starts_word(body, 'if') .or. starts_word(body, 'end') .or. starts_word(body, 'else') .or. &
            starts_word(body, 'do') .or. starts_word(body, 'select') .or. starts_word(body, 'block') .or. &
            starts_word(body, 'associate') .or. starts_word(body, 'where') .or. starts_word(body, 'forall') .or. &
            starts_word(body, 'case') .or. starts_word(body, 'critical')) return
        ! (A construct with a name, n: do.)
        if (index(body, ':') > 1) then
            if (verify(body(1:index(body, ':') - 1), 'abcdefghijklmnopqrstuvwxyz0123456789_') == 0 .and. &
                body(index(body, ':') + 1:min(len(body), index(body, ':') + 1)) /= ':') return
        end if
        ok = .true.
    contains
        logical function starts_word(s, w)
            character(*), intent(in) :: s, w
            starts_word = .false.
            if (len(s) < len(w)) return
            if (s(1:len(w)) /= w) return
            if (len(s) == len(w)) then
                starts_word = .true.
            else
                starts_word = verify(s(len(w) + 1:len(w) + 1), 'abcdefghijklmnopqrstuvwxyz0123456789_') /= 0
            end if
        end function starts_word
    end function one_line_body

    !> Unless `--keep-if-constructs`, the IF construct written so far from position
    !> at of out (its IF line and a body, without END IF) made an IF
    !> statement, if (c) statement, where its body is one line that an IF
    !> statement may hold and the result fits on a line; whether it was.
    logical function collapse_if(at) result(done)
        integer, intent(in) :: at
        character(:), allocatable :: head, rest, body, code, c
        integer :: nl, i
        character :: q
        done = .false.
        if (.not. one_line_ifs) return
        if (at < 1 .or. at > len(out)) return
        nl = index(out(at:), achar(10))
        if (nl == 0) return
        head = out(at:at + nl - 2)
        rest = out(at + nl:)
        if (len(head) < 6) return
        if (head(len(head) - 5:) /= ') then' .or. index(head, '!') > 0) return
        if (.not. one_line_body(rest)) return
        body = trim(adjustl(rest(1:len(rest) - 1)))
        ! (Its trailing comment, kept for the end.)
        code = body
        c = ''
        q = ' '
        do i = 1, len(body)
            if (q /= ' ') then
                if (body(i:i) == q) q = ' '
            else if (body(i:i) == '"' .or. body(i:i) == "'") then
                q = body(i:i)
            else if (body(i:i) == '!') then
                code = trim(body(1:i - 1))
                c = '  '//body(i:)
                exit
            end if
        end do
        head = head(1:len(head) - 4)//code//c
        if (len(head) > 132) return
        out = out(1:at - 1)//head//achar(10)
        done = .true.
    end function collapse_if

    recursive subroutine emit_logical_if(st, lb)
        integer, value :: st
        character(*), intent(in) :: lb
        character(:), allocatable :: saved, block_body, body, code, c
        integer :: arm, i, nl
        character :: q
        arm = kid(st, 1)
        ! (The statement, written once, into block_body.)
        saved = out
        out = ''
        call emit_block(arm)
        block_body = out
        out = saved
        nl = index(block_body, achar(10))
        body = ''
        if (one_line_body(block_body)) body = trim(adjustl(block_body(1:nl - 1)))
        if (len(body) == 0) then
            call put(lb//'if ('//cond_text(nodes(arm)%a)//') then')
            out = out//block_body
            call put('end if')
            return
        end if
        ! (Its trailing comment, kept for the end.)
        code = body
        c = ''
        q = ' '
        do i = 1, len(body)
            if (q /= ' ') then
                if (body(i:i) == q) q = ' '
            else if (body(i:i) == '"' .or. body(i:i) == "'") then
                q = body(i:i)
            else if (body(i:i) == '!') then
                code = trim(body(1:i - 1))
                c = body(i:)
                exit
            end if
        end do
        call put(lb//'if ('//cond_text(nodes(arm)%a)//') '//code)
        if (no_comments .and. len(c) > 0) then
            if (.not. directive_comment(c)) c = ''
        end if
        if (len(c) > 0) then
            cap_next = .true.
            c = cased(c)
            nl = len(out) - 1
            i = index(out(1:nl), achar(10), back=.true.)
            if (nl - i + 2 + len(c) <= 132) then
                out = out(1:nl)//'  '//c//achar(10)
            else
                out = out(1:i)//repeat(' ', 4*depth)//c//achar(10)//out(i + 1:)
            end if
        end if
    end subroutine emit_logical_if

    recursive subroutine emit_block(b)
        integer, value :: b
        call emit_range_in(b, 1, nkids(b))
    end subroutine emit_block

    !> IF construct st written as a SELECT CASE construct, if it is a chain
    !> that tests one scalar INTEGER or CHARACTER variable against literals:
    !> each condition v == c (or c == v), an .OR. of such, or for INTEGER a
    !> range lo <= v .AND. v <= hi; at least three tests, no two that a
    !> value meets both (the first would win, where overlapping cases are
    !> an error); ELSE as CASE DEFAULT. Evaluating the conditions in turn,
    !> which have no side effects, picks the same arm. Whether written.
    logical function select_chain(st, lb, cn) result(done)
        integer, value :: st
        character(*), intent(in) :: lb, cn
        type(str_t), allocatable :: cases(:), keys(:)
        integer(i8), allocatable :: los(:), his(:)
        character(:), allocatable :: v, items
        integer :: j, arm, ntest, ty, k, m
        logical :: ok
        done = .false.
        if (keep_if_chains .or. nkids(st) < 3) return
        v = ''
        ty = TT_NONE
        ntest = 0
        allocate (cases(nkids(st)), keys(0), los(0), his(0))
        do j = 1, nkids(st)
            arm = kid(st, j)
            if (nodes(arm)%a == 0) then
                if (j /= nkids(st)) return
                cases(j)%s = ''
                cycle
            end if
            items = ''
            ok = .true.
            call collect(nodes(arm)%a, ok)
            if (.not. ok) return
            cases(j)%s = items
            ntest = ntest + 1
        end do
        if (ntest < 3) return
        ! (No value in two cases.)
        do k = 1, size(los)
            do m = k + 1, size(los)
                if (los(k) <= his(m) .and. los(m) <= his(k)) return
            end do
        end do
        do k = 1, size(keys)
            do m = k + 1, size(keys)
                if (keys(k)%s == keys(m)%s) return
            end do
        end do
        call put(lb//cn//'select case ('//v//')')
        do j = 1, nkids(st)
            arm = kid(st, j)
            if (len(cases(j)%s) == 0) then
                call put('case default'//end_name(st))
            else
                call put('case ('//cases(j)%s//')'//end_name(st))
            end if
            call emit_block(arm)
        end do
        call put('end select'//end_name(st))
        done = .true.
    contains
        !> The case values condition c gives, added to items (ok false if
        !> it is not of the form).
        recursive subroutine collect(c, ok)
            integer, value :: c
            logical, intent(inout) :: ok
            integer :: a, b, x, lo, hi
            if (.not. ok) return
            if (nodes(c)%kind /= N_BINARY) then
                ok = .false.
                return
            end if
            a = nodes(c)%a
            b = nodes(c)%b
            select case (nodes(c)%op)
            case (OP_OR)
                call collect(a, ok)
                call collect(b, ok)
            case (OP_EQ)
                if (is_sel(a)) then
                    x = b
                else if (is_sel(b)) then
                    x = a
                else
                    ok = .false.
                    return
                end if
                call add_value(x, x, ok)
            case (OP_AND)
                ! lo <= v .and. v <= hi (either way round, >= too).
                lo = bound(a, .true.)
                hi = bound(b, .false.)
                if (lo == 0 .or. hi == 0) then
                    lo = bound(b, .true.)
                    hi = bound(a, .false.)
                end if
                if (lo == 0 .or. hi == 0 .or. ty /= TT_INT) then
                    ok = .false.
                    return
                end if
                call add_value(lo, hi, ok)
            case default
                ok = .false.
            end select
        end subroutine collect
        !> The literal that comparison c bounds the selector by, from below
        !> (low) or above, or 0.
        integer function bound(c, low) result(lit)
            integer, value :: c
            logical, intent(in) :: low
            lit = 0
            if (nodes(c)%kind /= N_BINARY) return
            select case (nodes(c)%op)
            case (OP_LE)
                ! (lo <= v, or v <= hi.)
                if (low .and. is_sel(nodes(c)%b)) lit = nodes(c)%a
                if (.not. low .and. is_sel(nodes(c)%a)) lit = nodes(c)%b
            case (OP_GE)
                if (low .and. is_sel(nodes(c)%a)) lit = nodes(c)%b
                if (.not. low .and. is_sel(nodes(c)%b)) lit = nodes(c)%a
            end select
            if (lit /= 0) then
                if (.not. int_literal(lit)) lit = 0
            end if
        end function bound
        !> Whether e is the selector: the first such name seen fixes it, a
        !> scalar INTEGER or CHARACTER variable.
        logical function is_sel(e) result(yes)
            integer, value :: e
            yes = .false.
            if (nodes(e)%kind /= N_NAME .or. e > size(ann)) return
            if (len(v) == 0) then
                if (ann(e)%rank /= 0) return
                if (ann(e)%ty /= TT_INT .and. ann(e)%ty /= TT_CHAR) return
                if (ann(e)%callee /= CALLEE_NONE) return
                v = expr_text(e)
                ty = ann(e)%ty
            end if
            yes = expr_text(e) == v
        end function is_sel
        !> Whether e is an INTEGER literal, signed or not.
        logical function int_literal(e) result(yes)
            integer, value :: e
            integer :: q
            q = e
            if (nodes(q)%kind == N_UNARY .and. (nodes(q)%op == OP_NEG .or. nodes(q)%op == OP_PLUS)) q = nodes(q)%a
            yes = nodes(q)%kind == N_INT
        end function int_literal
        !> The value of INTEGER literal e (int_literal).
        integer(i8) function int_value(e) result(val)
            integer, value :: e
            integer :: q, ios
            character(:), allocatable :: s
            q = e
            if (nodes(q)%kind == N_UNARY) q = nodes(q)%a
            s = nodes(q)%name
            if (index(s, '_') > 0) s = s(1:index(s, '_') - 1)
            read (s, *, iostat=ios) val
            if (ios /= 0) val = 0
            if (nodes(e)%kind == N_UNARY .and. nodes(e)%op == OP_NEG) val = -val
        end function int_value
        !> Case value lo (or range lo:hi) added to items, and to the values
        !> checked for overlap.
        subroutine add_value(lo, hi, ok)
            integer, value :: lo, hi
            logical, intent(inout) :: ok
            character(:), allocatable :: s
            if (ty == TT_INT) then
                if (.not. int_literal(lo) .or. .not. int_literal(hi)) then
                    ok = .false.
                    return
                end if
                los = [los, int_value(lo)]
                his = [his, int_value(hi)]
                if (los(size(los)) > his(size(his))) then
                    ok = .false.
                    return
                end if
                s = expr_text(lo)
                if (hi /= lo) s = s//':'//expr_text(hi)
            else
                ! (A CHARACTER literal of default kind; compared as == does,
                ! trailing blanks aside.)
                if (nodes(lo)%kind /= N_STR .or. nodes(lo)%b /= 0) then
                    ok = .false.
                    return
                end if
                keys = [keys, str_t(trim(nodes(lo)%name))]
                s = expr_text(lo)
            end if
            if (len(items) > 0) items = items//', '
            items = items//s
        end subroutine add_value
    end function select_chain

    function end_name(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        s = ''
        if (len(nodes(st)%name) > 0) s = ' '//nodes(st)%name
    end function end_name

    !> The Fortran backend: derived-type definition st written as Fortran; a
    !> parameterized type as written, or (lowered) as a type for each of its
    !> instances.
    subroutine emit_typedef(st)
        integer, value :: st
        character(:), allocatable :: s
        integer :: j, i, k, pl
        if (nodes(st)%b /= 0 .and. .not. lower_pdts) then
            ! A parameterized type, as written.
            pl = nodes(st)%b
            s = 'type'
            if (nodes(st)%ival == 1) s = s//', private'
            if (nodes(st)%ival == 2) s = s//', public'
            s = s//' :: '//nodes(st)%name//'('
            do k = 1, nkids(pl)
                if (k > 1) s = s//', '
                s = s//nodes(kid(pl, k))%name
            end do
            call put(s//')')
            depth = depth + 1
            if (nodes(st)%c == 1) call put('private')
            do j = 1, nkids(st)
                call put(decl_text(kid(st, j)))
            end do
            depth = depth - 1
            call put('end type '//nodes(st)%name)
            return
        end if
        if (nodes(st)%b /= 0) then
            ! A parameterized type: each of its instances.
            pl = nodes(st)%b
            do i = 1, ninst
                if (insts(i)%node /= st) cycle
                nsub = nkids(pl)
                if (allocated(sub_names)) deallocate (sub_names, sub_vals)
                allocate (sub_names(nsub), sub_vals(nsub))
                do k = 1, nsub
                    sub_names(k)%s = nodes(kid(pl, k))%name
                    sub_vals(k) = insts(i)%vals(k)
                end do
                s = 'type'
                if (nodes(st)%ival == 1) s = s//', private'
                if (nodes(st)%ival == 2) s = s//', public'
                call put(s//' :: '//insts(i)%key)
                depth = depth + 1
                if (nodes(st)%c == 1) call put('private')
                do j = 1, nkids(st)
                    if (iand(nodes(kid(st, j))%ival, int(DECL_KIND + DECL_LEN, kind=i8)) /= 0) cycle
                    call put(decl_text(kid(st, j)))
                end do
                depth = depth - 1
                call put('end type '//insts(i)%key)
                nsub = 0
            end do
            return
        end if
        s = 'type'
        if (nodes(st)%op == 1) s = s//', abstract'
        if (nodes(st)%ival == 1) s = s//', private'
        if (nodes(st)%ival == 2) s = s//', public'
        if (nodes(st)%a /= 0) s = s//', extends('//nodes(nodes(st)%a)%name//')'
        call put(s//' :: '//nodes(st)%name)
        depth = depth + 1
        if (nodes(st)%c == 1) call put('private')
        do j = 1, nkids(st)
            call put(decl_text(kid(st, j)))
        end do
        depth = depth - 1
        call put('end type '//nodes(st)%name)
    end subroutine emit_typedef

    recursive function use_text(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        if (nodes(st)%op == 1) then
            s = 'use, intrinsic :: '//nodes(st)%name
        else
            s = 'use '//nodes(st)%name
        end if
        if (nodes(st)%ival == 1) then
            s = s//', only: '//names_text(st, .true.)
        else if (nkids(st) > 0) then
            if (len(names_text(st, .true.)) > 0) s = s//', '//names_text(st, .true.)
        end if
    end function use_text

    !> The declaration st, or with only, only its entity only (a VALUE array
    !> among them is then declared INTENT(IN), not VALUE: see value copies).
    recursive function decl_text(st, only, omit, add_intent) result(s)
        integer, value :: st
        integer, intent(in), optional :: only
        !> The entities left out (written by themselves).
        logical, intent(in), optional :: omit(:)
        !> An INTENT the typing inferred for the dummies, ", intent(in)".
        character(*), intent(in), optional :: add_intent
        character(:), allocatable :: s
        integer :: j, e
        integer(i8) :: at
        logical :: first, dim_attr
        integer :: nshared
        at = nodes(st)%ival
        if (present(only)) then
            if (entity_rank(st, kid(st, only)) > 0 .and. iand(at, int(DECL_VALUE, kind=i8)) /= 0) then
                at = at - DECL_VALUE
                if (iand(at, int(DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT, kind=i8)) == 0) &
                    at = at + DECL_INTENT_IN
            end if
        end if
        if (nodes(st)%op == BASE_IMPLICIT .and. ann(st)%ty /= TT_NONE) then
            ! (DIMENSION x(n) and the like: the implicit type, made explicit.)
            s = type_text(ann(st))
        else if (nodes(st)%op == BASE_IMPLICIT) then
            ! Attributes alone, as in EXTERNAL f (the leading comma goes).
            s = ''
        else if (has(DECL_CLASS)) then
            s = 'class('//type_name_in(st)//')'
        else
            s = type_spec(nodes(st)%op, nodes(st)%a, nodes(st)%c, int(at), type_name_in(st))
        end if
        if (has(DECL_KIND)) s = s//', kind'
        if (has(DECL_LEN)) s = s//', len'
        if (has(DECL_EXTERNAL)) s = s//', external'
        if (has(DECL_PARAMETER)) s = s//', parameter'
        if (has(DECL_ALLOCATABLE)) s = s//', allocatable'
        if (has(DECL_POINTER)) s = s//', pointer'
        if (has(DECL_TARGET)) s = s//', target'
        if (has(DECL_INTENT_IN)) s = s//', intent(in)'
        if (present(add_intent)) s = s//add_intent
        if (has(DECL_INTENT_OUT)) s = s//', intent(out)'
        if (has(DECL_INTENT_INOUT)) s = s//', intent(inout)'
        if (has(DECL_OPTIONAL)) s = s//', optional'
        if (has(DECL_SAVE)) s = s//', save'
        if (has(DECL_VALUE)) s = s//', value'
        if (has(DECL_VOLATILE)) s = s//', volatile'
        if (has(DECL_CONTIGUOUS)) s = s//', contiguous'
        if (has(DECL_PROTECTED)) s = s//', protected'
        if (has(DECL_PUBLIC)) s = s//', public'
        if (has(DECL_PRIVATE)) s = s//', private'
        ! (DIMENSION only where it gives two or more of the entities written
        ! their shape; else each its own, x(n), which reads more easily. A
        ! statement of attributes alone keeps it, having nothing else.)
        dim_attr = .false.
        if (nodes(st)%b /= 0) then
            nshared = 0
            do j = 1, nkids(st)
                if (present(omit)) then
                    if (omit(j)) cycle
                end if
                if (present(only)) then
                    if (j /= only) cycle
                end if
                if (nodes(kid(st, j))%b == 0) nshared = nshared + 1
            end do
            dim_attr = nshared > 1 .or. (nodes(st)%op == BASE_IMPLICIT .and. ann(st)%ty == TT_NONE)
        end if
        if (dim_attr) s = s//', dimension('//shape_text(nodes(st)%b)//')'
        if (nodes(st)%op == BASE_IMPLICIT .and. ann(st)%ty == TT_NONE) s = s(3:)
        s = s//' :: '
        first = .true.
        do j = 1, nkids(st)
            e = kid(st, j)
            if (present(omit)) then
                if (omit(j)) cycle
            end if
            if (present(only)) then
                if (j /= only) cycle
            else if (.not. first) then
                s = s//', '
            end if
            first = .false.
            s = s//nodes(e)%name
            if (assumed_dummy(nodes(e)%name)) then
                ! (x(:) for x(n), x(0:) for x(0:n): --assumed-shape.)
                if (nodes(e)%b /= 0) then
                    s = s//'('//assumed_text(nodes(e)%b)//')'
                else
                    s = s//'('//assumed_text(nodes(st)%b)//')'
                end if
            else if (nodes(e)%b /= 0) then
                s = s//'('//shape_text(nodes(e)%b)//')'
            else if (nodes(st)%b /= 0 .and. .not. dim_attr) then
                s = s//'('//shape_text(nodes(st)%b)//')'
            end if
            if (nodes(e)%a /= 0) then
                if (nodes(e)%ival == 1) then
                    s = s//' => '//expr_text(nodes(e)%a)
                else
                    ! (The definition of a kind, rk = kind(1d0), with its
                    ! literals as written: not kind(1.0_rk).)
                    in_kind_def = is_kind_call(nodes(e)%a)
                    s = s//' = '//expr_text(nodes(e)%a)
                    in_kind_def = .false.
                end if
            end if
        end do
    contains
        logical function has(bit)
            integer, value :: bit
            has = iand(at, int(bit, kind=i8)) /= 0
        end function has
    end function decl_text

    !> The derived type that declaration st names: an instance's own name for
    !> a parameterized type.
    function type_name_in(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        s = nodes(st)%name
        if (lower_pdts .and. decl_inst(st) > 0) then
            s = insts(decl_inst(st))%key
        else if (nodes(st)%d /= 0) then
            s = s//'('//params_text(nodes(st)%d)//')'
        end if
    end function type_name_in

    !> The names in N_ACCESS or N_USE list st, an instance's for a
    !> parameterized type (none if it has none); for USE, renames as "a => b".
    function names_text(st, renames) result(s)
        integer, value :: st
        logical, intent(in) :: renames
        character(:), allocatable :: s
        integer :: j, k, i
        s = ''
        do j = 1, nkids(st)
            k = kid(st, j)
            if (pdt_ref(k) > 0 .and. lower_pdts) then
                do i = 1, ninst
                    if (insts(i)%node /= pdt_ref(k)) cycle
                    if (len(s) > 0) s = s//', '
                    s = s//insts(i)%key
                end do
                cycle
            end if
            ! (A PUBLIC or PRIVATE list: not module procedures left out, nor
            ! the module's variables, constants and types.)
            if (.not. renames .and. is_pruned_name(nodes(k)%name)) cycle
            if (.not. renames .and. access_mod > 0) then
                if (has_key(pruned_ents, nodes(access_mod)%name//':'//nodes(k)%name)) cycle
            end if
            ! (--specifics: not generics left out; a PRIVATE list, not
            ! specifics made PUBLIC.)
            if (renames) then
                if (nodes(k)%a /= 0) then
                    if (has_key(replaced_keys, nodes(st)%name//':'//nodes(nodes(k)%a)%name)) cycle
                else
                    if (has_key(replaced_keys, nodes(st)%name//':'//nodes(k)%name)) cycle
                end if
            else if (access_mod > 0) then
                if (has_key(replaced_keys, nodes(access_mod)%name//':'//nodes(k)%name)) cycle
                if (nodes(st)%ival == 1 .and. has_key(pub_keys, nodes(access_mod)%name//':'//nodes(k)%name)) cycle
            end if
            if (renames .and. env_use_item(st, k)) cycle
            if (len(s) > 0) s = s//', '
            s = s//nodes(k)%name
            if (renames .and. nodes(k)%a /= 0) s = s//' => '//nodes(nodes(k)%a)%name
        end do
        ! (--specifics: the specifics a unit references, in its ONLY list.)
        if (renames .and. allocated(only_use)) then
            do j = 1, size(only_use)
                if (only_use(j) /= st) cycle
                if (any([(nodes(kid(st, i))%name == only_name(j)%s .and. nodes(kid(st, i))%a == 0, &
                          i=1, nkids(st))])) cycle
                if (len(s) > 0) s = s//', '
                s = s//only_name(j)%s
            end do
        end if
    end function names_text

    !> Whether item k of USE statement st is PROCEDURE_NAME, SOURCE_FILE or
    !> SOURCE_LINE of ISO_FORTRAN_ENV (F2028), which gfortran lacks: their
    !> references are written as their values, and the names left out.
    logical function env_use_item(st, k) result(yes)
        integer, value :: st, k
        yes = .false.
        if (nodes(st)%name /= 'iso_fortran_env') return
        if (nodes(k)%a /= 0) then
            yes = any(ENV_NAMES == nodes(nodes(k)%a)%name)
        else
            yes = any(ENV_NAMES == nodes(k)%name)
        end if
    end function env_use_item

    !> Whether key is in list.
    logical function has_key(list, key) result(yes)
        type(str_t), allocatable, intent(in) :: list(:)
        character(*), intent(in) :: key
        integer :: q
        yes = .false.
        if (.not. allocated(list)) return
        do q = 1, size(list)
            if (list(q)%s == key) then
                yes = .true.
                return
            end if
        end do
    end function has_key

    subroutine add_key(list, key)
        type(str_t), allocatable, intent(inout) :: list(:)
        character(*), intent(in) :: key
        if (has_key(list, key)) return
        list = [list, str_t(key)]
    end subroutine add_key

    !> (--specifics) Whether reference e is written as one to its specific.
    logical function is_specific(e) result(yes)
        integer, value :: e
        yes = .false.
        if (.not. allocated(spec_ok)) return
        if (e <= 0 .or. e > size(spec_ok)) return
        yes = spec_ok(e)
    end function is_specific

    !> The procedure CALL st calls, as written: its specific (--specifics).
    function called_name(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        s = nodes(st)%name
        if (is_specific(st)) s = ann(st)%specific
    end function called_name

    logical function is_pruned_name(name) result(yes)
        character(*), intent(in) :: name
        integer :: q
        yes = .false.
        if (.not. allocated(pruned_names)) return
        do q = 1, size(pruned_names)
            if (pruned_names(q)%s == name) then
                yes = .true.
                return
            end if
        end do
    end function is_pruned_name

    !> The local variables and named constants nothing refers to
    !> (unused_locals), left out of the translated units kept: the main
    !> program, procedures and their internal procedures, and their BLOCK
    !> constructs. Again after each removal, for a constant used only in the
    !> declaration of one left out (n of real :: a(n)); and variables named
    !> only by DATA, with the DATA sets that name nothing else. Not one
    !> of derived type where the program has a FINAL procedure (leaving it
    !> out would leave out its finalization), nor a coarray.
    subroutine prune_locals(root)
        integer, value :: root
        integer :: i, j, u
        logical :: finals
        finals = .false.
        do i = 1, size(nodes)
            if (nodes(i)%kind == N_BINDING) then
                if (iand(nodes(i)%ival, 8_i8) /= 0) finals = .true.
            end if
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            select case (nodes(u)%kind)
            case (N_PROGRAM, N_FUNCTION)
                call unit(u)
            case (N_MODULE)
                if (.not. unit_ok(u) .or. pruned(u)) cycle
                do j = 1, nkids(u)
                    if (nodes(kid(u, j))%kind == N_FUNCTION) call unit(kid(u, j))
                end do
            end select
        end do
    contains
        recursive subroutine unit(u)
            integer, value :: u
            integer, allocatable :: ents(:), decls(:), blocks(:)
            logical, allocatable :: constant(:)
            integer :: k, j, b, removed
            if (pruned(u) .or. .not. unit_ok(u)) return
            if (index(nodes(u)%name, ' ') > 0) return
            do
                call block_scopes(u, blocks)
                blocks = [u, blocks]
                removed = 0
                do b = 1, size(blocks)
                    call unused_locals(blocks(b), ents, decls, constant)
                    do k = 1, size(ents)
                        if (nodes(ents(k))%c /= 0) cycle
                        if (finals .and. (nodes(decls(k))%op == BASE_DERIVED .or. &
                                          iand(nodes(decls(k))%ival, int(DECL_CLASS, kind=i8)) /= 0)) cycle
                        call note_omitted(nodes(ents(k))%name)
                        call remove(decls(k), ents(k))
                        if (nkids(decls(k)) == 0) call remove(blocks(b), decls(k))
                        removed = removed + 1
                    end do
                end do
                removed = removed + data_only(u)
                if (removed == 0) exit
            end do
            do k = 1, nkids(u)
                if (nodes(kid(u, k))%kind /= N_CONTAINS) cycle
                do j = 1, nkids(kid(u, k))
                    if (nodes(kid(kid(u, k), j))%kind == N_FUNCTION) call unit(kid(kid(u, k), j))
                end do
            end do
        end subroutine unit

        subroutine remove(parent, x)
            integer, value :: parent, x
            integer :: z
            do z = 1, nkids(parent)
                if (kid(parent, z) == x) then
                    call drop_kid(parent, z)
                    return
                end if
            end do
        end subroutine remove

        !> The variables of u named only by DATA, taken out with the DATA
        !> sets all of whose objects are such variables; how many.
        integer function data_only(u) result(removed)
            integer, value :: u
            integer, allocatable :: ents(:), decls(:)
            character(:), allocatable :: only, rest, roots
            integer :: k, j, st, ds
            removed = 0
            call data_only_locals(u, ents, decls)
            if (size(ents) == 0) return
            only = '|'
            do k = 1, size(ents)
                only = only//nodes(ents(k))%name//'|'
            end do
            ! (The sets naming only such variables go; the names of the
            ! others' objects, rest, stay.)
            rest = '|'
            do k = nkids(u), 1, -1
                st = kid(u, k)
                if (nodes(st)%kind /= N_DATA) cycle
                do j = nkids(st), 1, -1
                    ds = kid(st, j)
                    roots = '|'
                    if (nodes(ds)%a > 0) call data_roots(nodes(ds)%a, roots)
                    if (all_in(roots, only)) then
                        call drop_kid(st, j)
                    else
                        rest = rest//roots(2:)
                    end if
                end do
                if (nkids(st) == 0) call drop_kid(u, k)
            end do
            do k = 1, size(ents)
                if (index(rest, '|'//nodes(ents(k))%name//'|') > 0) cycle
                call note_omitted(nodes(ents(k))%name)
                call remove(decls(k), ents(k))
                if (nkids(decls(k)) == 0) call remove(u, decls(k))
                removed = removed + 1
            end do
        end function data_only

        !> The names of the variables of DATA objects under x, added to roots
        !> ("|a|b|").
        recursive subroutine data_roots(x, roots)
            integer, value :: x
            character(:), allocatable, intent(inout) :: roots
            integer :: q
            if (x <= 0) return
            select case (nodes(x)%kind)
            case (N_ARGLIST)
                do q = 1, nkids(x)
                    call data_roots(kid(x, q), roots)
                end do
            case (N_NAME, N_CALL)
                roots = roots//nodes(x)%name//'|'
            case (N_IMPLIED_DO)
                do q = 1, nkids(x)
                    call data_roots(kid(x, q), roots)
                end do
            case (N_COMPONENT, N_SUBSTR)
                call data_roots(nodes(x)%a, roots)
            case default
                roots = roots//'$|'
            end select
        end subroutine data_roots

        !> Whether every name of list ("|a|b|") is in set, and there is one.
        logical function all_in(list, set) result(yes)
            character(*), intent(in) :: list, set
            integer :: p, q
            yes = len(list) > 1
            p = 2
            do while (p <= len(list))
                q = index(list(p:), '|') + p - 1
                if (index(set, '|'//list(p:q - 1)//'|') == 0) yes = .false.
                p = q + 1
            end do
        end function all_in
    end subroutine prune_locals

    !> The units to leave out (pruned): external procedures, modules and
    !> module procedures that nothing kept refers to by name, starting from
    !> the main program. Kept code refers to every name in it: a module's
    !> specification part (type-bound procedures and USE lists keep the
    !> procedures they name; PUBLIC and PRIVATE lists do not), the whole of
    !> a procedure. A generic interface of a module (translated, not copied)
    !> keeps only the specifics that references to it resolve to (the
    !> typing's ann%specific), or all of them where that is not known: a
    !> reference without it, one from a unit copied as written, any
    !> ASSIGNMENT(=), or, with a copied unit kept, any OPERATOR. Modules
    !> copied as written keep all their procedures; BLOCK DATA is always
    !> kept. (By name, so a variable named like a procedure keeps it: never
    !> too little.)
    subroutine prune_units(root)
        integer, value :: root
        type(str_t), allocatable :: refs(:)
        integer, allocatable :: cand(:), host(:), gens(:), ghost(:)
        logical, allocatable :: kept(:), seen(:), gall(:), gdone(:)
        integer :: nrefs, ncand, i, j, u, f, g, q, cur_u, cur_host
        logical :: changed, any_copied, copied_now
        logical, allocatable :: gelig(:), gkeep(:)
        !> The declarations and derived types of modules' specification
        !> parts (ent: the entity, or the N_TYPEDEF; edecl: its declaration,
        !> or 0; ehost: its module's place in cand), each kept only if kept
        !> code names it.
        integer, allocatable :: ent(:), edecl(:), ehost(:)
        logical, allocatable :: ekept(:)
        if (allocated(pruned)) deallocate (pruned)
        allocate (pruned(size(nodes)))
        pruned = .false.
        pruned_names = [str_t ::]
        pruned_ents = [str_t ::]
        allocate (ent(0), edecl(0), ehost(0), ekept(0))
        if (allocated(spec_ok)) deallocate (spec_ok, replaced)
        allocate (spec_ok(size(nodes)), replaced(size(nodes)))
        spec_ok = .false.
        replaced = .false.
        replaced_keys = [str_t ::]
        pub_keys = [str_t ::]
        only_name = [str_t ::]
        only_use = [integer ::]
        cur_u = 0
        cur_host = 0
        if (keep_unused .and. .not. use_specifics) return
        allocate (refs(64), seen(size(nodes)))
        nrefs = 0
        seen = .false.
        ! Candidates: external procedures, modules, module procedures
        ! (host: their module's place in cand).
        allocate (cand(0), host(0), gens(0), ghost(0))
        any_copied = .false.
        do i = 1, nkids(root)
            u = kid(root, i)
            select case (nodes(u)%kind)
            case (N_FUNCTION)
                if (index(nodes(u)%name, ' ') > 0) cycle
                cand = [cand, u]
                host = [host, 0]
            case (N_MODULE)
                if (allocated(external_modules)) then
                    if (any(external_modules == nodes(u)%name)) cycle
                end if
                cand = [cand, u]
                host = [host, 0]
                j = size(cand)
                do f = 1, nkids(u)
                    if (nodes(kid(u, f))%kind == N_INTERFACE .and. unit_ok(u)) then
                        ! (A generic interface of specifics: kept as used.)
                        if (len(nodes(kid(u, f))%name) > 0 .and. generic_list(kid(u, f))) then
                            gens = [gens, kid(u, f)]
                            ghost = [ghost, j]
                        end if
                    end if
                    if (nodes(kid(u, f))%kind /= N_FUNCTION) cycle
                    cand = [cand, kid(u, f)]
                    host = [host, j]
                end do
            end select
        end do
        allocate (gall(size(gens)), gdone(size(gens)), gelig(size(gens)), gkeep(size(gens)))
        gall = .false.
        gdone = .false.
        gkeep = .false.
        ! (--specifics: generics of specifics of their own module only, not
        ! of defined assignment.)
        do g = 1, size(gens)
            gelig(g) = use_specifics .and. index(nodes(gens(g))%name, 'assignment(') /= 1
            do q = 1, nkids(gens(g))
                if (.not. own_procedure(cand(ghost(g)), nodes(kid(gens(g), q))%name)) gelig(g) = .false.
            end do
        end do
        ncand = size(cand)
        allocate (kept(ncand))
        kept = .false.
        if (keep_unused) then
            ! (--specifics with --keep-unused: everything kept, for the
            ! references.)
            kept = .true.
            do i = 1, ncand
                cur_host = 0
                if (host(i) > 0) cur_host = cand(host(i))
                call collect(cand(i), nodes(cand(i))%kind == N_MODULE)
            end do
        end if
        do i = 1, nkids(root)
            u = kid(root, i)
            cur_host = 0
            if (nodes(u)%kind == N_PROGRAM) call collect(u, .false.)
            ! (BLOCK DATA, named with a blank.)
            if (nodes(u)%kind == N_FUNCTION .and. index(nodes(u)%name, ' ') > 0) call collect(u, .false.)
        end do
        changed = .true.
        do while (changed)
            changed = .false.
            ! Generic interfaces whose specifics are all kept.
            do g = 1, size(gens)
                if (gdone(g) .or. .not. kept(ghost(g))) cycle
                if (index(nodes(gens(g))%name, 'assignment(') == 1 .or. &
                    (any_copied .and. index(nodes(gens(g))%name, 'operator(') == 1)) gall(g) = .true.
                if (.not. gall(g)) cycle
                gdone(g) = .true.
                changed = .true.
                do q = 1, nkids(gens(g))
                    call add_ref(nodes(kid(gens(g), q))%name)
                end do
            end do
            ! The declarations of kept modules that kept code names.
            do i = 1, size(ent)
                if (ekept(i)) cycle
                if (.not. kept(ehost(i))) cycle
                if (.not. referenced(nodes(ent(i))%name)) cycle
                ekept(i) = .true.
                changed = .true.
                cur_u = cand(ehost(i))
                cur_host = 0
                copied_now = .false.
                if (edecl(i) == 0) then
                    call walk(ent(i))
                else
                    call walk(ent(i))
                    if (allocated(nodes(edecl(i))%name)) call add_ref(nodes(edecl(i))%name)
                    call walk(nodes(edecl(i))%a)
                    call walk(nodes(edecl(i))%b)
                    call walk(nodes(edecl(i))%c)
                    call walk(nodes(edecl(i))%d)
                end if
            end do
            do i = 1, ncand
                if (kept(i)) cycle
                if (host(i) > 0) then
                    if (.not. kept(host(i))) cycle
                end if
                if (.not. referenced(nodes(cand(i))%name)) then
                    ! (A module copied as written keeps its procedures.)
                    if (host(i) == 0) cycle
                    if (unit_ok(cand(host(i)))) cycle
                end if
                kept(i) = .true.
                changed = .true.
                cur_host = 0
                if (host(i) > 0) cur_host = cand(host(i))
                call collect(cand(i), nodes(cand(i))%kind == N_MODULE)
            end do
        end do
        do i = 1, ncand
            if (kept(i)) cycle
            pruned(cand(i)) = .true.
            if (host(i) > 0) pruned_names = [pruned_names, str_t(nodes(cand(i))%name)]
        end do
        ! (Declarations and types of kept modules nothing names: taken out
        ! of the tree, and a declaration left with no entity with them.)
        do i = size(ent), 1, -1
            if (ekept(i) .or. .not. kept(ehost(i))) cycle
            pruned_ents = [pruned_ents, str_t(nodes(cand(ehost(i)))%name//':'//nodes(ent(i))%name)]
            call note_omitted(nodes(ent(i))%name)
            if (edecl(i) == 0) then
                call remove_kid(cand(ehost(i)), ent(i))
            else
                call remove_kid(edecl(i), ent(i))
                if (nkids(edecl(i)) == 0) call remove_kid(cand(ehost(i)), edecl(i))
            end if
        end do
        ! --specifics: generic interfaces every reference to which is to a
        ! specific procedure are left out.
        do g = 1, size(gens)
            if (.not. gelig(g) .or. gall(g) .or. gkeep(g) .or. any_copied) cycle
            if (.not. kept(ghost(g))) cycle
            replaced(gens(g)) = .true.
            replaced_keys = [replaced_keys, str_t(nodes(cand(ghost(g)))%name//':'//nodes(gens(g))%name)]
        end do
        if (keep_unused) return
        ! Generic interfaces left with no specific: left out too.
        do g = 1, size(gens)
            if (.not. kept(ghost(g))) cycle
            if (replaced(gens(g))) cycle
            if (any([(.not. is_pruned_name(nodes(kid(gens(g), q))%name), q=1, nkids(gens(g)))])) cycle
            pruned(gens(g)) = .true.
            pruned_names = [pruned_names, str_t(nodes(gens(g))%name)]
        end do
    contains
        subroutine remove_kid(parent, x)
            integer, value :: parent, x
            integer :: z
            do z = 1, nkids(parent)
                if (kid(parent, z) == x) then
                    call drop_kid(parent, z)
                    return
                end if
            end do
        end subroutine remove_kid

        !> (--specifics) Reference n, to specific sp of a generic: written as a
        !> reference to sp where its generic interface is eligible and the
        !> unit has its module, which then makes sp PUBLIC if needed (and
        !> the unit's USE ONLY lists of it name it); otherwise the generic
        !> interface stays.
        subroutine to_specific(n, sp)
            integer, value :: n
            character(*), intent(in) :: sp
            integer :: w, m, z
            select case (nodes(n)%kind)
            case (N_CALL, N_CALL_STMT, N_BINARY)
            case (N_UNARY)
                if (nodes(n)%ival == 1) return
            case default
                return
            end select
            do w = 1, size(gens)
                if (.not. any([(nodes(kid(gens(w), z))%name == sp, z=1, nkids(gens(w)))])) cycle
                m = cand(ghost(w))
                if (.not. gelig(w) .or. spec_ok(n)) then
                    gkeep(w) = .true.
                    cycle
                end if
                if (.not. has_module(m, sp)) then
                    gkeep(w) = .true.
                    cycle
                end if
                spec_ok(n) = .true.
                if (cur_u == m .or. cur_host == m) cycle
                call add_key(pub_keys, nodes(m)%name//':'//sp)
                call note_only(cur_u, m, sp)
                if (cur_host /= 0) call note_only(cur_host, m, sp)
            end do
        end subroutine to_specific

        !> Whether the unit being walked has module m, its specific sp by
        !> that name: it is m or in m, or it or its module USEs m (not
        !> renaming sp).
        logical function has_module(m, sp) result(yes)
            integer, value :: m
            character(*), intent(in) :: sp
            yes = cur_u == m .or. cur_host == m
            if (yes) return
            if (uses_of(cur_u, m, sp) < 0) return
            if (cur_host /= 0) then
                if (uses_of(cur_host, m, sp) < 0) return
            end if
            yes = uses_of(cur_u, m, sp) > 0
            if (cur_host /= 0) yes = yes .or. uses_of(cur_host, m, sp) > 0
        end function has_module

        !> The USE statements of module m in unit u: their number, or -1 when
        !> one renames sp.
        integer function uses_of(u, m, sp) result(k)
            integer, value :: u, m
            character(*), intent(in) :: sp
            integer :: z, y, x
            k = 0
            do z = 1, nkids(u)
                x = kid(u, z)
                if (nodes(x)%kind /= N_USE) cycle
                if (nodes(x)%name /= nodes(m)%name) cycle
                do y = 1, nkids(x)
                    if (nodes(kid(x, y))%a == 0) cycle
                    if (nodes(nodes(kid(x, y))%a)%name == sp) then
                        k = -1
                        return
                    end if
                end do
                k = k + 1
            end do
        end function uses_of

        !> The USE ONLY statements of module m in unit u: also naming sp.
        subroutine note_only(u, m, sp)
            integer, value :: u, m
            character(*), intent(in) :: sp
            integer :: z, x, y
            do z = 1, nkids(u)
                x = kid(u, z)
                if (nodes(x)%kind /= N_USE) cycle
                if (nodes(x)%name /= nodes(m)%name .or. nodes(x)%ival /= 1) cycle
                do y = 1, size(only_use)
                    if (only_use(y) == x .and. only_name(y)%s == sp) exit
                end do
                if (y <= size(only_use)) cycle
                only_use = [only_use, x]
                only_name = [only_name, str_t(sp)]
            end do
        end subroutine note_only

        !> Whether module m contains a procedure named name.
        logical function own_procedure(m, name) result(yes)
            integer, value :: m
            character(*), intent(in) :: name
            integer :: z
            yes = .false.
            do z = 1, nkids(m)
                if (nodes(kid(m, z))%kind == N_FUNCTION .and. nodes(kid(m, z))%name == name) yes = .true.
            end do
        end function own_procedure

        !> Whether interface block x is a list of specific procedures (MODULE
        !> PROCEDURE names only).
        logical function generic_list(x) result(yes)
            integer, value :: x
            integer :: w
            yes = nkids(x) > 0
            do w = 1, nkids(x)
                if (nodes(kid(x, w))%kind /= N_NAME) yes = .false.
            end do
        end function generic_list

        !> Entity (or type) x of declaration d (0 for a type) of module u, a
        !> candidate.
        subroutine add_ent(x, d, u)
            integer, value :: x, d, u
            integer :: z
            do z = 1, ncand
                if (cand(z) == u) exit
            end do
            ent = [ent, x]
            edecl = [edecl, d]
            ehost = [ehost, z]
            ekept = [ekept, .false.]
        end subroutine add_ent

        !> Whether declaration x must stay whatever names it: BIND(C), which
        !> C code may name.
        logical function bound_decl(x) result(yes)
            integer, value :: x
            yes = iand(nodes(x)%ival, int(DECL_BIND, kind=i8)) /= 0
        end function bound_decl

        logical function referenced(name) result(yes)
            character(*), intent(in) :: name
            integer :: q
            yes = .false.
            do q = 1, nrefs
                if (refs(q)%s == name) then
                    yes = .true.
                    return
                end if
            end do
        end function referenced

        subroutine add_ref(name)
            character(*), intent(in) :: name
            type(str_t), allocatable :: tmp(:)
            if (len(name) == 0) return
            if (referenced(name)) return
            if (nrefs == size(refs)) then
                allocate (tmp(2*nrefs))
                tmp(1:nrefs) = refs(1:nrefs)
                call move_alloc(tmp, refs)
            end if
            nrefs = nrefs + 1
            refs(nrefs)%s = name
        end subroutine add_ref

        !> The names in unit u: for a module (spec_only), in its
        !> specification part.
        subroutine collect(u, spec_only)
            integer, value :: u
            logical, intent(in) :: spec_only
            integer :: q, x, w
            ! (A unit copied as written has no typing: its references to
            ! generics keep all their specifics.)
            copied_now = .not. unit_ok(u)
            if (copied_now) any_copied = .true.
            cur_u = u
            do q = 1, nkids(u)
                x = kid(u, q)
                if (spec_only .and. nodes(x)%kind == N_FUNCTION) cycle
                if (nodes(x)%kind == N_ACCESS) cycle
                if (any(gens == x)) cycle
                ! (A translated module's declarations and types: kept as
                ! named, prune_units.)
                if (spec_only .and. .not. keep_unused .and. .not. copied_now .and. &
                    nodes(u)%kind == N_MODULE) then
                    if (nodes(x)%kind == N_TYPEDEF .and. allocated(nodes(x)%name)) then
                        call add_ent(x, 0, u)
                        cycle
                    end if
                    if (nodes(x)%kind == N_DECL .and. .not. bound_decl(x)) then
                        do w = 1, nkids(x)
                            call add_ent(kid(x, w), x, u)
                        end do
                        cycle
                    end if
                end if
                call walk(x)
            end do
            call walk(nodes(u)%a)
            call walk(nodes(u)%b)
            ! (A function's prefix type: TYPE(t) FUNCTION f.)
            if (nodes(u)%kind == N_FUNCTION) call walk(nodes(u)%d)
        end subroutine collect

        !> For prune_units: the names referenced under n, a generic's resolved
        !> specific (or every one of that name where that is not known).
        recursive subroutine walk(n)
            integer, value :: n
            integer :: q
            integer :: w
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            if (allocated(nodes(n)%name)) call add_ref(nodes(n)%name)
            ! (The kind of a literal, dp of 1.5_dp: in its text.)
            if (nodes(n)%kind == N_INT .or. nodes(n)%kind == N_REAL) then
                q = index(nodes(n)%name, '_', back=.true.)
                if (q > 0) call add_ref(nodes(n)%name(q + 1:))
            end if
            ! A reference to a generic: the specific it resolves to, or all.
            if (n <= size(ann)) then
                if (allocated(ann(n)%specific) .and. .not. copied_now) then
                    call add_ref(ann(n)%specific)
                    if (use_specifics) call to_specific(n, ann(n)%specific)
                end if
            end if
            if (allocated(nodes(n)%name) .and. size(gens) > 0) then
                if (nodes(n)%kind == N_CALL .or. nodes(n)%kind == N_CALL_STMT) then
                    ! (Every generic of that name: by name, never too little.)
                    do w = 1, size(gens)
                        if (nodes(gens(w))%name /= nodes(n)%name) cycle
                        if (copied_now) then
                            gall(w) = .true.
                        else if (n > size(ann)) then
                            gall(w) = .true.
                        else if (.not. allocated(ann(n)%specific)) then
                            gall(w) = .true.
                        end if
                    end do
                end if
            end if
            call walk(nodes(n)%a)
            call walk(nodes(n)%b)
            call walk(nodes(n)%d)
            ! (In N_TYPEDEF and N_FUNCTION, c is a flag or a base type.)
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) call walk(nodes(n)%c)
            ! (READ and WRITE: DECIMAL= and the other mode specifiers, SIZE=
            ! and IOMSG= variables.)
            call walk(nodes(n)%modes)
            if (nodes(n)%kind == N_READ) call walk(int(nodes(n)%ival))
            if (nodes(n)%kind == N_READ .or. nodes(n)%kind == N_PRINT) call walk(nodes(n)%op)
            do q = 1, nkids(n)
                call walk(kid(n, q))
            end do
        end subroutine walk
    end subroutine prune_units

    !> An intrinsic or derived type: base, kind expression, CHARACTER length
    !> expression (with DECL_LEN_STAR or DECL_LEN_COLON in flags), type name.
    recursive function type_spec(base, kexpr, lexpr, flags, tname) result(s)
        integer, value :: base, kexpr, lexpr, flags
        character(*), intent(in) :: tname
        character(:), allocatable :: s, ln
        select case (base)
        case (BASE_INTEGER); s = 'integer'
        case (BASE_REAL); s = 'real'
        case (BASE_COMPLEX); s = 'complex'
        case (BASE_LOGICAL); s = 'logical'
        case (BASE_DOUBLE)
            s = 'double precision'
            if (dp_kinds) s = 'real(kind='//kind_used(TT_REAL, 8)//')'
        case (BASE_DCOMPLEX)
            s = 'double complex'
            if (dp_kinds) s = 'complex(kind='//kind_used(TT_COMPLEX, 8)//')'
        case (BASE_DERIVED); s = 'type('//tname//')'
        case (BASE_CHARACTER)
            ln = ''
            if (iand(flags, DECL_LEN_STAR) /= 0) then
                ln = '*'
            else if (iand(flags, DECL_LEN_COLON) /= 0) then
                ln = ':'
            else if (lexpr /= 0) then
                ln = expr_text(lexpr)
            end if
            s = 'character'
            if (len(ln) > 0 .and. kexpr /= 0) then
                s = s//'(len='//ln//', kind='//expr_text(kexpr)//')'
            else if (len(ln) > 0) then
                s = s//'(len='//ln//')'
            else if (kexpr /= 0) then
                s = s//'(kind='//expr_text(kexpr)//')'
            end if
            return
        case default; s = '?'
        end select
        if (kexpr /= 0 .and. base /= BASE_DERIVED .and. base /= BASE_DOUBLE .and. base /= BASE_DCOMPLEX) then
            ! (REAL(8), REAL*8, COMPLEX(8), COMPLEX*16: as DOUBLE PRECISION.)
            if (dp_kinds .and. (base == BASE_REAL .and. is_int_lit(kexpr, 8) .or. &
                                base == BASE_COMPLEX .and. is_int_lit(kexpr, 8))) then
                s = s//'(kind='//kind_used(TT_REAL, 8)//')'
            else
                s = s//'('//expr_text(kexpr)//')'
            end if
        end if
    contains
        !> Whether x is the integer literal v (a kind=, as in KIND=8, too).
        logical function is_int_lit(x, v) result(yes)
            integer, value :: x, v
            integer :: y
            yes = .false.
            y = x
            if (nodes(y)%kind == N_KWARG) y = nodes(y)%a
            if (y <= 0) return
            if (nodes(y)%kind /= N_INT) return
            if (.not. allocated(nodes(y)%name)) return
            yes = nodes(y)%name == int_str(int(v, kind=i8))
        end function is_int_lit
    end function type_spec

    !> Whether name, declared in the unit being written, is a dummy that
    !> `--assumed-shape` declares assumed shape: of a procedure of the
    !> module, whose callers have its explicit interface (assumable_dummy).
    logical function assumed_dummy(name) result(yes)
        character(*), intent(in) :: name
        yes = .false.
        if (allocated(wrap_arrays)) then
            yes = index(wrap_arrays, '|'//name//'|') > 0
            return
        end if
        if (callback_shape(cur_u, name)) then
            yes = .true.
            return
        end if
        if (.not. assumed_shape .or. cur_u <= 0) return
        if (.not. allocated(in_pmod)) return
        if (cur_u > size(in_pmod)) return
        if (.not. in_pmod(cur_u)) return
        if (.not. dummy_of(name)) return
        yes = assumable_dummy(cur_u, name)
    end function assumed_dummy

    !> Whether dummy nm of procedure u takes assumed shape from a library's
    !> interface (cb_shapes, --callback-shape=assumed).
    logical function callback_shape(u, nm) result(yes)
        integer, value :: u
        character(*), intent(in) :: nm
        integer :: q
        yes = .false.
        if (.not. allocated(cb_shapes) .or. u <= 0) return
        if (u > size(cb_shapes)) return
        if (.not. allocated(cb_shapes(u)%s)) return
        if (nodes(u)%a <= 0) return
        do q = 1, min(nkids(nodes(u)%a), len(cb_shapes(u)%s))
            if (nodes(kid(nodes(u)%a, q))%name == nm) yes = cb_shapes(u)%s(q:q) == 'a'
        end do
    end function callback_shape

    !> The module written after the module of procedures with
    !> --assumed-shape-wrappers, pmod_as: it uses pmod, making its public
    !> entities its own, and for each public procedure with explicit-shape
    !> dummies whose bounds are other dummies, total(n, x, s) with x(n), a
    !> wrapper total_as(x, s) taking them assumed shape, x(:), which calls
    !> the procedure with n = size(x) (a section copied in and out as the
    !> standard says), checking that arrays sharing a bound agree in size;
    !> and a generic interface total of both. Not a procedure with a bound
    !> that is not a dummy alone or a constant (x(2*n)), a lower bound that
    !> is not a constant, a bound dummy that may change, is OPTIONAL, or
    !> appears in a declaration otherwise, an assumed-size, OPTIONAL or
    !> procedure dummy, a dummy declared by two statements, nor a function
    !> with an array or CHARACTER result; those are listed in its header.
    !> text is the Fortran written, whose module pmod says which procedures
    !> are public.
    function wrapper_module(root, text) result(s)
        integer, value :: root
        character(*), intent(in) :: text
        character(:), allocatable :: s, body, skipped, pub, why, w, gens, renames, hidden
        integer :: i, u, save_u, q
        character(:), allocatable :: done, others
        s = ''
        done = '|'
        renames = ''
        hidden = ''
        pub = module_publics(text, pmod)
        body = ''
        skipped = ''
        gens = ''
        save_u = cur_u
        do i = 1, nkids(root)
            u = kid(root, i)
            if (.not. in_pmod(u)) cycle
            if (pub /= '*' .and. index(pub, '|'//nodes(u)%name//'|') == 0) cycle
            cur_u = u
            why = ''
            in_wrapper = .true.
            w = wrapper_of(u, why)
            in_wrapper = .false.
            if (len(why) > 0) then
                skipped = skipped//'!   '//nodes(u)%name//': '//why//achar(10)
            else if (len(w) > 0) then
                body = body//achar(10)//w
                gens = gens//'    interface '//nodes(u)%name//achar(10)//'        module procedure '// &
                       nodes(u)%name//'_es, '//nodes(u)%name//'_as'//achar(10)//'    end interface '// &
                       nodes(u)%name//achar(10)
                renames = renames//nodes(u)%name//'_es => '//nodes(u)%name//'|'
                done = done//nodes(u)%name//'|'
                if (len(hidden) > 0) hidden = hidden//', '
                hidden = hidden//nodes(u)%name//'_es'
            end if
        end do
        cur_u = save_u
        if (len(body) == 0) return
        s = achar(10)//'module '//pmod//'_as'//achar(10)// &
            '    ! Wrappers of the procedures of module'//achar(10)// &
            '    ! '//pmod//achar(10)// &
            '    ! taking their explicit-shape arrays assumed shape, x(:) for x(n), the'//achar(10)// &
            '    ! bounds given by the arrays'' sizes, and generic interfaces of the two'//achar(10)// &
            '    ! forms. USE this module instead of that one: it makes that module''s'//achar(10)// &
            '    ! public entities its own.'//achar(10)
        if (len(skipped) > 0) s = s//'    ! Not wrapped:'//achar(10)//replace_all(skipped, '!   ', '    !   ')
        ! (Each original renamed name_es, private, so that the generic of its
        ! name is not also the name of one of its specifics.)
        ! (Only lists: the public entities not wrapped under their names, the
        ! wrapped procedures as name_es; each list 100 names at most, as some
        ! compilers limit a statement's.)
        if (pub == '*') then
            w = '    use '//pmod//achar(10)//only_uses(pmod, renames)
        else
            others = '|'
            q = 1
            do while (q < len(pub))
                i = index(pub(q + 1:), '|')
                if (index(done, '|'//pub(q + 1:q + i - 1)//'|') == 0) others = others//pub(q + 1:q + i - 1)//'|'
                q = q + i
            end do
            w = only_uses(pmod, others(2:))//only_uses(pmod, renames)
        end if
        s = s//w//module_uses(text, pmod)// &
            '    implicit none (type, external)'//achar(10)//wrapped_line('    private :: '//hidden)//gens// &
            'contains'//body//'end module '//pmod//'_as'//achar(10)
        report = report//'module     '//pmod//'_as: assumed-shape wrappers'//achar(10)
    end function wrapper_module

    !> USE statements of module m with ONLY lists of the names in list
    !> ('a|b => c|'), 100 names to a statement.
    function only_uses(m, list) result(r)
        character(*), intent(in) :: m, list
        character(:), allocatable :: r, st
        integer :: p, k, n
        r = ''
        st = ''
        n = 0
        p = 1
        do while (p <= len(list))
            k = index(list(p:), '|')
            if (k == 0) exit
            if (k > 1) then
                if (n == 0) then
                    st = '    use '//m//', only: '//list(p:p + k - 2)
                else
                    st = st//', '//list(p:p + k - 2)
                end if
                n = n + 1
                if (n == 100) then
                    r = r//wrapped_line(st)
                    n = 0
                end if
            end if
            p = p + k
        end do
        if (n > 0) r = r//wrapped_line(st)
    end function only_uses

    !> Statement s (with its newline) continued over lines of at most 100
    !> characters, broken after a comma.
    function wrapped_line(s) result(r)
        character(*), intent(in) :: s
        character(:), allocatable :: r, rest
        integer :: k
        r = ''
        rest = s
        do while (len(rest) > 100)
            k = index(rest(1:98), ',', back=.true.)
            if (k == 0) exit
            r = r//rest(1:k)//' &'//achar(10)
            rest = '        '//adjustl(rest(k + 1:))
        end do
        r = r//rest//achar(10)
    end function wrapped_line

    !> The USE statements of the specification part of module m in text,
    !> whose kinds the wrappers' declarations may name (dp of sfort_kinds).
    function module_uses(text, m) result(r)
        character(*), intent(in) :: text, m
        character(:), allocatable :: r, ln
        integer :: p, q, ms
        r = ''
        ms = index(text, achar(10)//'module '//m//achar(10))
        if (ms == 0) return
        p = ms + 1
        do
            q = index(text(p:), achar(10))
            if (q == 0) exit
            ln = text(p:p + q - 2)
            p = p + q
            if (trim(adjustl(ln)) == 'contains' .or. index(adjustl(ln), 'end module') == 1) exit
            if (index(adjustl(ln), 'use ') == 1 .or. index(adjustl(ln), 'use,') == 1) r = r//ln//achar(10)
        end do
    end function module_uses

    !> The public procedures of module m in text, '|a|b|', or '*' if it is
    !> not PRIVATE by default.
    function module_publics(text, m) result(r)
        character(*), intent(in) :: text, m
        character(:), allocatable :: r, ln, acc
        integer :: p, q, ms
        logical :: priv
        r = '*'
        ms = index(text, achar(10)//'module '//m//achar(10))
        if (ms == 0) return
        p = ms + 1
        priv = .false.
        acc = '|'
        do
            q = index(text(p:), achar(10))
            if (q == 0) exit
            ln = trim(adjustl(text(p:p + q - 2)))
            p = p + q
            if (ln == 'contains' .or. index(ln, 'end module') == 1) exit
            if (ln == 'private') priv = .true.
            if (index(ln, 'public :: ') == 1) then
                ln = ln(11:)
                do
                    if (len(ln) > 0) then
                        if (ln(len(ln):len(ln)) == '&') then
                            acc = acc//replace_all(replace_all(ln(1:len(ln) - 1), ' ', ''), ',', '|')
                            q = index(text(p:), achar(10))
                            if (q == 0) exit
                            ln = trim(adjustl(text(p:p + q - 2)))
                            if (len(ln) > 0) then
                                if (ln(1:1) == '&') ln = ln(2:)
                            end if
                            p = p + q
                            cycle
                        end if
                    end if
                    acc = acc//replace_all(replace_all(ln, ' ', ''), ',', '|')//'|'
                    exit
                end do
            end if
        end do
        if (priv) r = acc
    end function module_publics

    !> The wrapper of procedure u (cur_u) for wrapper_module, or '' with
    !> why saying why there is none ('' too for a procedure with no bound to
    !> take from an array).
    function wrapper_of(u, why) result(s)
        integer, value :: u
        character(:), allocatable, intent(inout) :: why
        character(:), allocatable :: s, args, keep, decls, sets, checks, nm, bn, ext, callargs, rt
        integer :: args_n, j, d, st, e, q, sh, r, lo, nd, k, nuse
        character(:), allocatable :: bounds, arrays
        type(tinfo_t) :: ft
        logical :: isfn
        s = ''
        args_n = nodes(u)%a
        if (args_n <= 0) return
        isfn = nodes(u)%op /= 1
        bounds = '|'
        arrays = '|'
        sets = ''
        checks = ''
        ! (Each dummy: its declaration, one; the arrays' bounds.)
        do j = 1, nkids(args_n)
            nm = nodes(kid(args_n, j))%name
            if (nm == '*') then
                why = 'an alternate return'
                return
            end if
            if (dummy_procedure(u, nm)) then
                why = 'a dummy procedure, '//nm
                return
            end if
            nd = 0
            st = 0
            e = 0
            do q = 1, nkids(u)
                d = kid(u, q)
                if (nodes(d)%kind /= N_DECL) cycle
                do k = 1, nkids(d)
                    if (nodes(kid(d, k))%name == nm) then
                        nd = nd + 1
                        st = d
                        e = kid(d, k)
                    end if
                end do
            end do
            if (nd > 1) then
                why = nm//' is declared by two statements'
                return
            end if
            if (st == 0) cycle
            if (iand(nodes(st)%ival, int(DECL_OPTIONAL, kind=i8)) /= 0) then
                why = nm//' is OPTIONAL'
                return
            end if
            sh = nodes(e)%b
            if (sh == 0) sh = nodes(st)%b
            if (sh == 0) cycle
            if (iand(nodes(st)%ival, int(DECL_ALLOCATABLE + DECL_POINTER, kind=i8)) /= 0) cycle
            ! (Assumed shape already: as it is.)
            r = kid(sh, 1)
            if (nodes(r)%kind == N_RANGE) then
                if (nodes(r)%ival /= 1 .and. nodes(r)%b == 0) cycle
            end if
            do k = 1, nkids(sh)
                r = kid(sh, k)
                lo = 1
                ext = ''
                if (nodes(r)%kind == N_RANGE) then
                    if (nodes(r)%ival == 1) then
                        why = nm//' is assumed size'
                        return
                    end if
                    if (nodes(r)%a /= 0) then
                        if (nodes(nodes(r)%a)%kind /= N_INT) then
                            why = 'a lower bound of '//nm//' is not a constant'
                            return
                        end if
                        read (nodes(nodes(r)%a)%name, *) lo
                    end if
                    r = nodes(r)%b
                end if
                select case (nodes(r)%kind)
                case (N_INT)
                    cycle
                case (N_NAME)
                    bn = nodes(r)%name
                    ! (A named constant of u, as a literal: nothing to take
                    ! from the array.)
                    if (local_param(bn)) cycle
                    if (.not. dummy_of(bn)) then
                        why = 'a bound of '//nm//' is not a dummy argument'
                        return
                    end if
                case default
                    why = 'a bound of '//nm//' is an expression'
                    return
                end select
                ! (size(x, k) elements from lo: the bound lo + size - 1.)
                ext = 'size('//nm//', dim='//int_str(int(k, kind=i8))//')'
                if (lo > 1) ext = ext//' + '//int_str(int(lo - 1, kind=i8))
                if (lo < 1) ext = ext//' - '//int_str(int(1 - lo, kind=i8))
                if (index(bounds, '|'//bn//'|') == 0) then
                    bounds = bounds//bn//'|'
                    sets = sets//'        '//bn//' = '//ext//achar(10)
                else
                    checks = checks//'        if ('//ext//' /= '//bn//') error stop "'//nodes(u)%name// &
                             '_as: the sizes of the arrays do not agree"'//achar(10)
                end if
            end do
            arrays = arrays//nm//'|'
        end do
        if (bounds == '|') return
        ! (The bounds: INTEGER dummies nothing changes, not OPTIONAL, named in
        ! the declarations only as bounds.)
        q = 1
        do while (q < len(bounds))
            j = index(bounds(q + 1:), '|')
            bn = bounds(q + 1:q + j - 1)
            q = q + j
            if (.not. dummy_fixed(u, bn)) then
                why = 'its bound '//bn//' may change'
                return
            end if
            ft = name_tinfo(u, bn)
            if (ft%ty /= TT_INT .or. ft%rank /= 0) then
                why = 'its bound '//bn//' is not an INTEGER scalar'
                return
            end if
            ! (In the declarations of the dummies; locals such as w(n) are
            ! as they were, n having the value the caller would pass.)
            nuse = 0
            do k = 1, nkids(u)
                d = kid(u, k)
                if (nodes(d)%kind /= N_DECL) cycle
                if (.not. any([(dummy_of(nodes(kid(d, e))%name), e=1, nkids(d))])) cycle
                nuse = nuse + name_count(nodes(d)%a, bn) + name_count(nodes(d)%c, bn) + name_count(nodes(d)%b, bn)
                do e = 1, nkids(d)
                    if (dummy_of(nodes(kid(d, e))%name)) nuse = nuse + name_count(kid(d, e), bn)
                end do
            end do
            if (nuse /= bound_count(bn)) then
                why = 'its bound '//bn//' is used otherwise in the declarations of the dummies'
                return
            end if
        end do
        if (isfn) then
            ft = name_tinfo(u, nodes(u)%name)
            if (ft%rank /= 0 .or. ft%ty == TT_CHAR .or. ft%ty == TT_NONE) then
                why = 'a function with an array, CHARACTER or unknown result'
                return
            end if
        end if
        ! (The wrapper's dummies, declarations, and call.)
        keep = ''
        callargs = ''
        decls = ''
        do j = 1, nkids(args_n)
            nm = nodes(kid(args_n, j))%name
            if (j > 1) callargs = callargs//', '
            callargs = callargs//nm
            if (index(bounds, '|'//nm//'|') > 0) then
                decls = decls//'        '//type_text(name_tinfo(u, nm))//' :: '//nm//achar(10)
                cycle
            end if
            if (len(keep) > 0) keep = keep//', '
            keep = keep//nm
            decls = decls//dummy_decl(nm)
        end do
        ! (The USE statements and named constants of u its declarations may
        ! need, first.)
        rt = ''
        do k = 1, nkids(u)
            d = kid(u, k)
            if (nodes(d)%kind == N_USE) rt = rt//'        '//use_text(d)//achar(10)
        end do
        do k = 1, nkids(u)
            d = kid(u, k)
            if (nodes(d)%kind /= N_DECL) cycle
            if (iand(nodes(d)%ival, int(DECL_PARAMETER, kind=i8)) == 0) cycle
            rt = rt//'        '//decl_text(d)//achar(10)
        end do
        if (isfn) then
            s = '    function '//nodes(u)%name//'_as('//keep//') result('//nodes(u)%name//'_as_res)'//achar(10)
        else
            s = '    subroutine '//nodes(u)%name//'_as('//keep//')'//achar(10)
        end if
        s = s//rt//decls
        if (isfn) s = s//'        '//type_text(ft)//' :: '//nodes(u)%name//'_as_res'//achar(10)
        s = s//sets//checks
        if (isfn) then
            s = s//'        '//nodes(u)%name//'_as_res = '//nodes(u)%name//'_es('//callargs//')'//achar(10)// &
                '    end function '//nodes(u)%name//'_as'//achar(10)
        else
            s = s//'        call '//nodes(u)%name//'_es('//callargs//')'//achar(10)// &
                '    end subroutine '//nodes(u)%name//'_as'//achar(10)
        end if
    contains
        !> The declaration of dummy nm as the wrapper writes it: as u's, an
        !> explicit-shape array assumed shape (wrap_arrays), with the INTENT
        !> the backend gives it.
        function dummy_decl(nm) result(r)
            character(*), intent(in) :: nm
            character(:), allocatable :: r, it
            integer :: q2, k2, d2
            r = ''
            do q2 = 1, nkids(u)
                d2 = kid(u, q2)
                if (nodes(d2)%kind /= N_DECL) cycle
                do k2 = 1, nkids(d2)
                    if (nodes(kid(d2, k2))%name /= nm) cycle
                    it = ''
                    select case (in_dummy(d2, k2))
                    case (1); it = ', intent(in)'
                    case (2); it = ', intent(out)'
                    case (3); it = ', intent(inout)'
                    end select
                    if (index(arrays, '|'//nm//'|') > 0) wrap_arrays = '|'//nm//'|'
                    if (len(it) > 0) then
                        r = '        '//decl_text(d2, k2, add_intent=it)//achar(10)
                    else
                        r = '        '//decl_text(d2, k2)//achar(10)
                    end if
                    if (allocated(wrap_arrays)) deallocate (wrap_arrays)
                    return
                end do
            end do
            ! (Typed implicitly.)
            it = ''
            select case (inferred_intent(nm))
            case (1); it = ', intent(in)'
            case (2); it = ', intent(out)'
            case (3); it = ', intent(inout)'
            end select
            r = '        '//type_text(name_tinfo(u, nm))//it//' :: '//nm//achar(10)
        end function dummy_decl

        !> Whether bn is a named constant u declares.
        logical function local_param(bn) result(yes)
            character(*), intent(in) :: bn
            integer :: q2, k2, d2
            yes = .false.
            do q2 = 1, nkids(u)
                d2 = kid(u, q2)
                if (nodes(d2)%kind /= N_DECL) cycle
                if (iand(nodes(d2)%ival, int(DECL_PARAMETER, kind=i8)) == 0) cycle
                do k2 = 1, nkids(d2)
                    if (nodes(kid(d2, k2))%name == bn) yes = .true.
                end do
            end do
        end function local_param

        !> The number of times name bn appears in node x.
        recursive integer function name_count(x, bn) result(c)
            integer, value :: x
            character(*), intent(in) :: bn
            integer :: q2
            c = 0
            if (x <= 0) return
            if (nodes(x)%kind == N_NAME) then
                if (nodes(x)%name == bn) c = 1
                return
            end if
            c = name_count(nodes(x)%a, bn) + name_count(nodes(x)%b, bn) + name_count(nodes(x)%c, bn)
            do q2 = 1, nkids(x)
                c = c + name_count(kid(x, q2), bn)
            end do
        end function name_count

        !> The number of times bn is a whole bound of a dummy array.
        integer function bound_count(bn) result(c)
            character(*), intent(in) :: bn
            integer :: q2, k2, d2, s2, r2, m2
            c = 0
            do q2 = 1, nkids(u)
                d2 = kid(u, q2)
                if (nodes(d2)%kind /= N_DECL) cycle
                do k2 = 1, nkids(d2)
                    if (index(arrays, '|'//nodes(kid(d2, k2))%name//'|') == 0) cycle
                    s2 = nodes(kid(d2, k2))%b
                    if (s2 == 0) s2 = nodes(d2)%b
                    if (s2 == 0) cycle
                    do m2 = 1, nkids(s2)
                        r2 = kid(s2, m2)
                        if (nodes(r2)%kind == N_RANGE) r2 = nodes(r2)%b
                        if (r2 <= 0) cycle
                        if (nodes(r2)%kind /= N_NAME) cycle
                        if (nodes(r2)%name == bn) c = c + 1
                    end do
                end do
            end do
        end function bound_count
    end function wrapper_of

    !> Explicit shape sh written as the assumed shape of the same lower
    !> bounds: (:) for (n), (0:) for (0:n).
    function assumed_text(sh) result(s)
        integer, value :: sh
        character(:), allocatable :: s
        integer :: j, k
        s = ''
        do j = 1, nkids(sh)
            k = kid(sh, j)
            if (j > 1) s = s//', '
            if (nodes(k)%kind == N_RANGE) then
                if (nodes(k)%a /= 0) s = s//expr_text(nodes(k)%a)
            end if
            s = s//':'
        end do
    end function assumed_text

    recursive function shape_text(sh) result(s)
        integer, value :: sh
        character(:), allocatable :: s
        integer :: j, k
        s = ''
        do j = 1, nkids(sh)
            k = kid(sh, j)
            if (j > 1) s = s//', '
            if (nodes(k)%kind == N_RANGE) then
                if (nodes(k)%a /= 0) s = s//expr_text(nodes(k)%a)
                if (nodes(k)%ival == 1) then
                    if (nodes(k)%a /= 0) s = s//':'
                    s = s//'*'
                else
                    s = s//':'
                    if (nodes(k)%b /= 0) s = s//expr_text(nodes(k)%b)
                end if
            else
                s = s//expr_text(k)
            end if
        end do
    end function shape_text

    !> The kids of n (arguments, objects, specifiers), separated by commas.
    !> Element p of the rank-1 array v of a multiple subscript: an item of
    !> an array constructor, v(p) for a variable whose lower bound is 1 as
    !> declared, or v(lbound(v, 1) + p - 1).
    recursive function part_text(v, p) result(s)
        integer, value :: v, p
        character(:), allocatable :: s
        if (nodes(v)%kind == N_ARRAY_CONS) then
            s = expr_text(kid(v, p))
        else if (nodes(v)%kind == N_NAME .and. lower_bound_one(nodes(v)%name, cur_u)) then
            s = expr_text(v)//'('//int_str(int(p, kind=i8))//')'
        else
            s = expr_text(v)
            s = s//'(lbound('//s//', dim=1) + '//int_str(int(p - 1, kind=i8))//')'
        end if
    end function part_text

    recursive function list_text(n) result(s)
        integer, value :: n
        character(:), allocatable :: s
        integer :: j
        s = ''
        do j = 1, nkids(n)
            if (j > 1) s = s//', '
            s = s//expr_text(kid(n, j))
        end do
    end function list_text

    !> The actual arguments of function reference e: those given by position
    !> to an OPTIONAL dummy of a procedure with an explicit interface, and
    !> all after, with their keywords (optional_keywords).
    recursive function call_args_text(e) result(s)
        integer, value :: e
        character(:), allocatable :: s
        type(why_t), allocatable :: kws(:)
        integer :: j, at
        character(:), allocatable :: kw
        logical :: mask_first
        if (.not. keep_intrinsic_args .and. e <= size(ann)) then
            if (ann(e)%callee == CALLEE_INTRINSIC) then
                s = ''
                mask_first = .false.
                do j = 1, nkids(e)
                    if (j > 1) s = s//', '
                    if (nodes(kid(e, j))%kind /= N_KWARG) then
                        kw = intrinsic_keyword(nodes(e)%name, j, kid(e, j), mask_first)
                        if (len(kw) > 0) s = s//kw//'='
                    end if
                    s = s//expr_text(kid(e, j))
                end do
                return
            end if
        end if
        call optional_keywords(e, kws, at)
        if (at == 0) then
            s = list_text(e)
            return
        end if
        s = ''
        do j = 1, nkids(e)
            if (j > 1) s = s//', '
            if (len(kws(j)%s) > 0) s = s//kws(j)%s//'='
            s = s//expr_text(kid(e, j))
        end do
    end function call_args_text

    !> Whether format node f is NML=group.
    logical function nml_format(f)
        integer, value :: f
        nml_format = .false.
        if (f == 0) return
        nml_format = nodes(f)%kind == N_NAME .and. nodes(f)%ival == 1
    end function nml_format

    recursive function format_text(f) result(s)
        integer, value :: f
        character(:), allocatable :: s
        if (f == 0) then
            s = '*'
        else if (nodes(f)%kind == N_NAME .and. nodes(f)%ival == 1) then
            s = 'nml='//nodes(f)%name
        else
            s = expr_text(f)
        end if
    end function format_text

    !> The format of data transfer statement st as written, a constant one
    !> compacted (compact_format): for output (out), the number of items
    !> given where each is a scalar of one data edit descriptor (not
    !> COMPLEX or derived type, no implied DO), which shows the descriptors
    !> output stops before.
    recursive function io_format_text(st, out) result(s)
        integer, value :: st
        logical, intent(in) :: out
        character(:), allocatable :: s, c
        integer :: f, q, it, n
        s = format_text(nodes(st)%a)
        f = nodes(st)%a
        if (f <= 0) return
        if (nodes(f)%kind /= N_STR) return
        if (nodes(f)%b /= 0) return
        n = -1
        if (out) then
            n = nkids(st)
            do q = 1, nkids(st)
                it = kid(st, q)
                if (nodes(it)%kind == N_IMPLIED_DO .or. it > size(ann)) then
                    n = -1
                    exit
                end if
                if (ann(it)%rank /= 0 .or. .not. any(ann(it)%ty == [TT_INT, TT_REAL, TT_LOGICAL, TT_CHAR])) then
                    n = -1
                    exit
                end if
            end do
        end if
        c = spaced_commas(compact_format(nodes(f)%name, n))
        if (c /= nodes(f)%name) s = quoted(c)
    end function io_format_text

    !> Format fmt with one blank after each comma outside its strings, and
    !> none before: (2x, a30, g15.6, i8). Not one with a Hollerith edit
    !> descriptor (5Hab,cd), whose text a blank would change.
    function spaced_commas(fmt) result(r)
        character(*), intent(in) :: fmt
        character(:), allocatable :: r
        integer :: q
        character :: qt
        r = fmt
        qt = ' '
        do q = 2, len(fmt)
            if (qt /= ' ') then
                if (fmt(q:q) == qt) qt = ' '
            else if (fmt(q:q) == "'" .or. fmt(q:q) == '"') then
                qt = fmt(q:q)
            else if ((fmt(q:q) == 'h' .or. fmt(q:q) == 'H') .and. index('0123456789', fmt(q - 1:q - 1)) > 0) then
                return
            end if
        end do
        r = ''
        qt = ' '
        q = 1
        do while (q <= len(fmt))
            if (qt /= ' ') then
                r = r//fmt(q:q)
                if (fmt(q:q) == qt) qt = ' '
            else if (fmt(q:q) == "'" .or. fmt(q:q) == '"') then
                qt = fmt(q:q)
                r = r//fmt(q:q)
            else if (fmt(q:q) == ',') then
                r = trim(r)//', '
                do while (q < len(fmt))
                    if (fmt(q + 1:q + 1) /= ' ') exit
                    q = q + 1
                end do
            else
                r = r//fmt(q:q)
            end if
            q = q + 1
        end do
    end function spaced_commas

    !> Format fmt with adjacent data edit descriptors that are alike joined
    !> under one repeat count, f8.3,2f8.3 as 3f8.3; with nitems >= 1 output
    !> items (each taking one descriptor), also without the descriptors
    !> after the last one an item reaches, since output stops at the first
    !> data edit descriptor left without an item (F2023 13.4), and what
    !> follows it is never reached. A format with a parenthesized group, a
    !> colon, a scale factor or an item not understood is left as written;
    !> so is one nothing changes.
    function compact_format(fmt, nitems) result(r)
        character(*), intent(in) :: fmt
        integer, intent(in) :: nitems
        character(:), allocatable :: r, s, tok, d
        type(str_t), allocatable :: descs(:)
        integer, allocatable :: reps(:)
        logical, allocatable :: commas(:)
        integer :: q, q0, n, rep, i, used, total
        logical :: changed, comma
        character :: qt
        r = fmt
        ! (Squeezed: blanks outside strings gone, in lower case.)
        s = ''
        qt = ' '
        do q = 1, len(fmt)
            if (qt /= ' ') then
                s = s//fmt(q:q)
                if (fmt(q:q) == qt) qt = ' '
            else if (fmt(q:q) == "'" .or. fmt(q:q) == '"') then
                qt = fmt(q:q)
                s = s//fmt(q:q)
            else if (fmt(q:q) /= ' ') then
                s = s//lower(fmt(q:q))
            end if
        end do
        if (len(s) < 2) return
        if (s(1:1) /= '(' .or. s(len(s):len(s)) /= ')') return
        s = s(2:len(s) - 1)
        ! (The items: descs(i) the descriptor, reps(i) its repeat count, 0
        ! for one that is not a data edit descriptor, kept as written;
        ! commas(i) whether a comma is before it, which stays so next to a
        ! slash.)
        allocate (descs(0), reps(0), commas(0))
        q = 1
        comma = .false.
        do while (q <= len(s))
            if (s(q:q) == '/') then
                descs = [descs, str_t('/')]
                reps = [reps, 0]
                commas = [commas, comma]
                comma = .false.
                q = q + 1
                if (q <= len(s)) then
                    if (s(q:q) == ',') then
                        comma = .true.
                        q = q + 1
                    end if
                end if
                cycle
            end if
            q0 = q
            qt = ' '
            do while (q <= len(s))
                if (qt /= ' ') then
                    if (s(q:q) == qt) qt = ' '
                else if (s(q:q) == "'" .or. s(q:q) == '"') then
                    qt = s(q:q)
                else if (s(q:q) == ',' .or. s(q:q) == '/') then
                    exit
                else if (index('():', s(q:q)) > 0) then
                    return
                end if
                q = q + 1
            end do
            if (qt /= ' ') return
            tok = s(q0:q - 1)
            if (len(tok) == 0) return
            commas = [commas, comma]
            comma = .false.
            if (q <= len(s)) then
                if (s(q:q) == ',') then
                    comma = .true.
                    q = q + 1
                end if
            end if
            if (tok(1:1) == "'" .or. tok(1:1) == '"') then
                descs = [descs, str_t(tok)]
                reps = [reps, 0]
                cycle
            end if
            rep = 0
            i = 1
            do while (i <= len(tok))
                if (index('0123456789', tok(i:i)) == 0) exit
                rep = 10*rep + index('0123456789', tok(i:i)) - 1
                i = i + 1
            end do
            d = tok(i:)
            if (len(d) == 0) return
            if (i > 1 .and. rep == 0) return
            if (rep == 0) rep = 1
            if (data_desc(d)) then
                descs = [descs, str_t(d)]
                reps = [reps, rep]
            else if (control_desc(d)) then
                descs = [descs, str_t(tok)]
                reps = [reps, 0]
            else
                return
            end if
        end do
        n = size(reps)
        changed = .false.
        ! (Descriptors output never reaches: from the (nitems+1)th on.)
        total = sum(reps)
        if (nitems >= 1 .and. total > nitems) then
            used = 0
            do i = 1, n
                if (reps(i) == 0) cycle
                if (used + reps(i) > nitems) then
                    if (used < nitems) then
                        reps(i) = nitems - used
                        n = i
                    else
                        n = i - 1
                    end if
                    exit
                end if
                used = used + reps(i)
            end do
            changed = .true.
        end if
        ! (Alike neighbours joined.)
        i = 1
        do while (i < n)
            if (reps(i) > 0 .and. reps(i + 1) > 0) then
                if (descs(i)%s == descs(i + 1)%s) then
                    reps(i) = reps(i) + reps(i + 1)
                    descs(i + 1:n - 1) = descs(i + 2:n)
                    reps(i + 1:n - 1) = reps(i + 2:n)
                    commas(i + 1:n - 1) = commas(i + 2:n)
                    n = n - 1
                    changed = .true.
                    cycle
                end if
            end if
            i = i + 1
        end do
        if (.not. changed) return
        r = '('
        do i = 1, n
            if (i > 1) then
                if ((descs(i)%s /= '/' .and. descs(i - 1)%s /= '/') .or. commas(i)) r = r//','
            end if
            if (reps(i) > 1) r = r//int_str(int(reps(i), kind=i8))
            r = r//descs(i)%s
        end do
        r = r//')'
    contains
        !> Whether d (without a repeat count) is a data edit descriptor:
        !> A, or I, B, O, Z, F, E, EN, ES, EX, D, G, L with a width.
        logical function data_desc(d) result(yes)
            character(*), intent(in) :: d
            integer :: nl
            yes = .false.
            if (d == 'a') then
                yes = .true.
                return
            end if
            nl = 1
            if (len(d) >= 2) then
                if (d(1:2) == 'en' .or. d(1:2) == 'es' .or. d(1:2) == 'ex') nl = 2
            end if
            if (nl == 1 .and. index('abozfedgli', d(1:1)) == 0) return
            if (len(d) == nl) return
            if (index('0123456789', d(nl + 1:nl + 1)) == 0) return
            yes = verify(d(nl + 1:), '0123456789.e') == 0
        end function data_desc

        !> Whether d is a control edit descriptor that takes no item: nX,
        !> Tn, TLn, TRn, S, SP, SS, BN, BZ, DC, DP and the rounding modes.
        logical function control_desc(d) result(yes)
            character(*), intent(in) :: d
            yes = .false.
            select case (d)
            case ('x', 's', 'sp', 'ss', 'bn', 'bz', 'dc', 'dp', 'ru', 'rd', 'rz', 'rn', 'rc', 'rp')
                yes = .true.
            case default
                if (len(d) >= 2) then
                    if (d(1:2) == 'tl' .or. d(1:2) == 'tr') then
                        yes = verify(d(3:), '0123456789') == 0 .and. len(d) > 2
                    else if (d(1:1) == 't') then
                        yes = verify(d(2:), '0123456789') == 0
                    end if
                end if
            end select
        end function control_desc
    end function compact_format

    !> PRINT, or WRITE when there is more than a format.
    recursive function write_text(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        logical :: unformatted
        character(:), allocatable :: ft, items
        unformatted = nodes(st)%name == 'unformatted'
        if (ann(st)%at_lower) then
            ! AT (F2023): A, with each CHARACTER item trimmed.
            ft = quoted(at_as_a(nodes(nodes(st)%a)%name))
            items = at_items(st)
        else
            if (.not. unformatted) ft = io_format_text(st, .true.)
            items = list_text(st)
        end if
        if (nodes(st)%b == 0 .and. nodes(st)%c == 0 .and. nodes(st)%d == 0 .and. nodes(st)%op == 0 .and. &
            .not. unformatted .and. nodes(st)%branches == 0 .and. nodes(st)%modes == 0 .and. &
            .not. nml_format(nodes(st)%a) .and. nodes(st)%name /= 'parens') then
            s = 'print '//ft
            if (nkids(st) > 0) s = s//', '//items
            return
        end if
        s = 'write ('
        if (nodes(st)%b /= 0) then
            s = s//expr_text(nodes(st)%b)
        else
            s = s//'*'
        end if
        if (.not. unformatted) s = s//', '//ft
        s = s//control_specs(st)//')'
        if (nkids(st) > 0) s = s//' '//items
    end function write_text

    !> Format text with each AT edit descriptor as A (outside strings).
    function at_as_a(f) result(s)
        character(*), intent(in) :: f
        character(:), allocatable :: s
        integer :: i
        character :: q, prev, nxt
        s = ''
        q = ' '
        i = 1
        do while (i <= len(f))
            if (q /= ' ') then
                s = s//f(i:i)
                if (f(i:i) == q) q = ' '
                i = i + 1
                cycle
            end if
            if (f(i:i) == '''' .or. f(i:i) == '"') then
                q = f(i:i)
                s = s//f(i:i)
                i = i + 1
                cycle
            end if
            nxt = ' '
            if (i < len(f)) nxt = f(i + 1:i + 1)
            if ((f(i:i) == 'a' .or. f(i:i) == 'A') .and. (nxt == 't' .or. nxt == 'T')) then
                prev = ','
                if (i > 1) prev = f(i - 1:i - 1)
                nxt = ')'
                if (i + 2 <= len(f)) nxt = f(i + 2:i + 2)
                if (index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_', prev) == 0 .and. &
                    index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_0123456789', nxt) == 0) then
                    s = s//f(i:i)
                    i = i + 2
                    cycle
                end if
            end if
            s = s//f(i:i)
            i = i + 1
        end do
    end function at_as_a

    !> The items of a PRINT or WRITE with AT edits: CHARACTER scalars as
    !> trim(x), CHARACTER arrays as their temporary's elements, trimmed.
    recursive function at_items(n) result(s)
        integer, value :: n
        character(:), allocatable :: s, nm
        integer :: j, x
        s = ''
        do j = 1, nkids(n)
            x = kid(n, j)
            if (j > 1) s = s//', '
            if (nodes(x)%kind == N_IMPLIED_DO) then
                s = s//'('//at_items(x)//', '//expr_text(nodes(x)%a)//' = '//expr_text(nodes(x)%b)//', '// &
                    expr_text(nodes(x)%c)
                if (nodes(x)%d /= 0) s = s//', '//expr_text(nodes(x)%d)
                s = s//')'
            else if (at_no(x) > 0) then
                nm = 'sfort_items'//int_str(int(at_no(x), kind=i8))
                s = s//'(trim('//nm//'(sfort_k)), sfort_k = 1, size('//nm//'))'
            else if (at_no(x) < 0) then
                nm = expr_text(x)
                s = s//'(trim('//nm//'(sfort_k)), sfort_k = lbound('//nm//', dim=1), ubound('//nm//', dim=1))'
            else if (ann(x)%at_trim) then
                s = s//'trim('//expr_text(x)//')'
            else
                s = s//expr_text(x)
            end if
        end do
    end function at_items

    recursive function read_text(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        logical :: unformatted
        unformatted = nodes(st)%name == 'unformatted'
        if (nodes(st)%b == 0 .and. nodes(st)%c == 0 .and. nodes(st)%d == 0 .and. nodes(st)%op == 0 .and. &
            nodes(st)%ival == 0 .and. .not. unformatted .and. nodes(st)%branches == 0 .and. nodes(st)%modes == 0 .and. &
            .not. nml_format(nodes(st)%a) .and. nodes(st)%name /= 'parens') then
            s = 'read '//io_format_text(st, .false.)
            if (nkids(st) > 0) s = s//', '//list_text(st)
            return
        end if
        s = 'read ('
        if (nodes(st)%b /= 0) then
            s = s//expr_text(nodes(st)%b)
        else
            s = s//'*'
        end if
        if (.not. unformatted) s = s//', '//io_format_text(st, .false.)
        if (nodes(st)%ival /= 0) s = s//', size='//expr_text(int(nodes(st)%ival))
        s = s//control_specs(st)//')'
        if (nkids(st) > 0) s = s//' '//list_text(st)
    end function read_text

    !> IOSTAT=, ADVANCE=, IOMSG= and the branch specifiers (END=, ERR=, EOR=).
    recursive function control_specs(st) result(s)
        integer, value :: st
        character(:), allocatable :: s
        integer :: j, k
        s = ''
        if (nodes(st)%c /= 0) s = s//', iostat='//expr_text(nodes(st)%c)
        if (nodes(st)%d /= 0) s = s//', advance='//expr_text(nodes(st)%d)
        if (nodes(st)%op /= 0) s = s//', iomsg='//expr_text(nodes(st)%op)
        if (nodes(st)%branches /= 0) then
            do j = 1, nkids(nodes(st)%branches)
                k = kid(nodes(st)%branches, j)
                s = s//', '//nodes(k)%name//'='//int_str(nodes(k)%ival)
            end do
        end if
        if (nodes(st)%modes /= 0) then
            do j = 1, nkids(nodes(st)%modes)
                k = kid(nodes(st)%modes, j)
                s = s//', '//nodes(k)%name//'='//expr_text(nodes(k)%a)
            end do
        end if
    end function control_specs

    ! ------------------------------------------------------------------ expressions
    integer function prec(e)
        integer, value :: e
        prec = P_PRIMARY
        if (is_specific(e)) return
        select case (nodes(e)%kind)
        case (N_BINARY)
            select case (nodes(e)%op)
            case (OP_DEFINED); prec = P_DEFINED
            case (OP_EQV, OP_NEQV); prec = P_EQV
            case (OP_OR); prec = P_OR
            case (OP_AND); prec = P_AND
            case (OP_EQ, OP_NE, OP_LT, OP_LE, OP_GT, OP_GE); prec = P_REL
            case (OP_CONCAT); prec = P_CONCAT
            case (OP_ADD, OP_SUB); prec = P_ADD
            case (OP_MUL, OP_DIV); prec = P_MUL
            case (OP_POW); prec = P_POW
            end select
        case (N_UNARY)
            if (nodes(e)%ival == 1) return
            select case (nodes(e)%op)
            case (OP_NOT); prec = P_NOT
            case (OP_NEG, OP_PLUS); prec = P_ADD
            case (OP_DEFINED); prec = P_UDEF
            end select
        end select
    end function prec

    function op_text(op, name) result(s)
        integer, value :: op
        character(*), intent(in) :: name
        character(:), allocatable :: s
        select case (op)
        case (OP_ADD); s = ' + '
        case (OP_SUB); s = ' - '
        case (OP_MUL); s = '*'
        case (OP_DIV); s = '/'
        case (OP_POW); s = '**'
        case (OP_EQ); s = ' == '
        case (OP_NE); s = ' /= '
        case (OP_LT); s = ' < '
        case (OP_LE); s = ' <= '
        case (OP_GT); s = ' > '
        case (OP_GE); s = ' >= '
        case (OP_AND); s = ' .and. '
        case (OP_OR); s = ' .or. '
        case (OP_EQV); s = ' .eqv. '
        case (OP_NEQV); s = ' .neqv. '
        case (OP_CONCAT); s = '//'
        case (OP_NOT); s = '.not. '
        case (OP_NEG); s = '-'
        case (OP_PLUS); s = '+'
        case default; s = ' '//name//' '
        end select
    end function op_text

    !> Whether e is a reference to KIND.
    logical function is_kind_call(e) result(yes)
        integer, value :: e
        yes = .false.
        if (e <= 0) return
        if (nodes(e)%kind /= N_CALL) return
        yes = nodes(e)%name == 'kind'
    end function is_kind_call

    !> Whether e is a relation: ==, /=, <, <=, > or >=.
    logical function is_relation(e) result(yes)
        integer, value :: e
        yes = .false.
        if (e <= 0) return
        if (nodes(e)%kind /= N_BINARY) return
        yes = any(nodes(e)%op == [OP_EQ, OP_NE, OP_LT, OP_LE, OP_GT, OP_GE])
    end function is_relation

    !> The side of relation e that flippable does not take as a literal:
    !> its right if its left is one, else its left.
    integer function variable_side(e) result(x)
        integer, value :: e
        if (flippable(e)) then
            x = nodes(e)%b
        else
            x = nodes(e)%a
        end if
    end function variable_side

    !> Whether relation e has a literal constant on its left (signed or
    !> not) and something else on its right, which m > 0.0 writes more
    !> plainly than 0.0 < m; the same test with the sides and the operator
    !> turned round (also for a NaN).
    logical function flippable(e) result(yes)
        integer, value :: e
        yes = .false.
        if (.not. is_relation(e)) return
        yes = literal(nodes(e)%a) .and. .not. literal(nodes(e)%b)
    contains
        recursive logical function literal(x) result(lit)
            integer, value :: x
            lit = .false.
            if (x <= 0) return
            select case (nodes(x)%kind)
            case (N_INT, N_REAL, N_LOGIC, N_STR, N_BOZ, N_CPLX)
                lit = .true.
            case (N_UNARY)
                if (nodes(x)%op == OP_NEG .or. nodes(x)%op == OP_PLUS) lit = literal(nodes(x)%a)
            end select
        end function literal
    end function flippable

    !> The Fortran backend: expression e written as Fortran source.
    recursive function expr_text(e) result(s)
        integer, value :: e
        character(:), allocatable :: s
        logical :: save_op, save_ch
        s = ''
        if (e == 0) return
        ! (An argument passed in a copy, assigned before the statement:
        ! copy_no.)
        if (allocated(copy_no)) then
            if (e > 0 .and. e <= size(copy_no)) then
                if (copy_no(e) > 0) then
                    s = 'sfort_copy'//int_str(int(copy_no(e), kind=i8))
                    return
                end if
            end if
        end if
        ! (The arguments and subscripts of a reference are not at the top: a
        ! product there stays tight, exp(b*log(z)).)
        if (nodes(e)%kind /= N_BINARY .and. nodes(e)%kind /= N_UNARY) then
            save_op = in_operand
            save_ch = in_chain
            in_operand = nodes(e)%kind == N_CALL
            in_chain = .false.
            s = expr_text_of(e)
            in_operand = save_op
            in_chain = save_ch
            return
        end if
        s = expr_text_of(e)
    end function expr_text

    !> Whether reference e, a section of an array of the unit being written,
    !> is all of it, so may be written as the array: each subscript a
    !> triplet from the declared lower bound, 1, to the declared upper bound
    !> (as written, or left out), stride 1, of an explicit-shape array that
    !> is neither ALLOCATABLE nor POINTER (assigning to the whole of one may
    !> reallocate it, or bounds other than 1 would change), with no variable
    !> in its bounds that the unit may define (an explicit-shape array's
    !> extent is fixed on entry). Not the string of a substring.
    logical function whole_section(e) result(yes)
        integer, value :: e
        integer :: q, st, k, sh, j, sp, rg, lo, hi
        yes = .false.
        if (keep_sections .or. in_substr .or. cur_u == 0 .or. nkids(e) == 0) return
        if (e > size(ann)) return
        if (ann(e)%callee /= CALLEE_NONE) return
        do j = 1, nkids(e)
            rg = kid(e, j)
            if (nodes(rg)%kind /= N_RANGE) return
            if (nodes(rg)%ival == 1) return
            if (nodes(rg)%c /= 0) then
                if (.not. is_one(nodes(rg)%c)) return
            end if
        end do
        sh = 0
        do q = 1, nkids(cur_u)
            st = kid(cur_u, q)
            if (nodes(st)%kind /= N_DECL) cycle
            do k = 1, nkids(st)
                if (nodes(kid(st, k))%name /= nodes(e)%name) cycle
                if (iand(nodes(st)%ival, int(DECL_ALLOCATABLE + DECL_POINTER, kind=i8)) /= 0) return
                sh = nodes(kid(st, k))%b
                if (sh == 0) sh = nodes(st)%b
                exit
            end do
            if (sh /= 0) exit
        end do
        if (sh == 0) return
        if (nkids(sh) /= nkids(e)) return
        do j = 1, nkids(sh)
            sp = kid(sh, j)
            lo = 0
            hi = sp
            if (nodes(sp)%kind == N_RANGE) then
                if (nodes(sp)%ival == 1 .or. nodes(sp)%b == 0) return
                lo = nodes(sp)%a
                hi = nodes(sp)%b
            end if
            if (lo /= 0) then
                if (.not. is_one(lo)) return
            end if
            if (.not. fixed_bound(hi)) return
            rg = kid(e, j)
            if (nodes(rg)%a /= 0) then
                if (.not. is_one(nodes(rg)%a)) return
            end if
            if (nodes(rg)%b /= 0) then
                if (expr_text(nodes(rg)%b) /= expr_text(hi)) return
            end if
        end do
        yes = .true.
    contains
        logical function is_one(x)
            integer, value :: x
            is_one = nodes(x)%kind == N_INT .and. nodes(x)%name == '1'
        end function is_one

        !> Whether bound x is literals, and dummy arguments the unit does
        !> not define or its own named constants, joined by operators (not
        !> a variable of a COMMON block or a module, which a procedure it
        !> calls may change).
        recursive logical function fixed_bound(x) result(ok)
            integer, value :: x
            ok = .false.
            select case (nodes(x)%kind)
            case (N_INT)
                ok = .true.
            case (N_NAME)
                if (local_constant(nodes(x)%name)) then
                    ok = .true.
                else if (dummy_of(nodes(x)%name)) then
                    ok = .not. stmts_define(cur_u, nodes(x)%name)
                end if
            case (N_BINARY)
                ok = fixed_bound(nodes(x)%a)
                if (ok) ok = fixed_bound(nodes(x)%b)
            case (N_UNARY)
                ok = fixed_bound(nodes(x)%a)
            end select
        end function fixed_bound

        logical function local_constant(nm) result(c)
            character(*), intent(in) :: nm
            integer :: q2, k2, d
            c = .false.
            do q2 = 1, nkids(cur_u)
                d = kid(cur_u, q2)
                if (nodes(d)%kind /= N_DECL) cycle
                if (iand(nodes(d)%ival, int(DECL_PARAMETER, kind=i8)) == 0) cycle
                do k2 = 1, nkids(d)
                    if (nodes(kid(d, k2))%name == nm) c = .true.
                end do
            end do
        end function local_constant
    end function whole_section

    !> expr_text of e, with in_operand and in_chain as they are.
    recursive function expr_text_of(e) result(s)
        integer, value :: e
        character(:), allocatable :: s
        character(:), allocatable :: nm, args
        integer :: p, x, z, la, rb, opx
        integer :: saved_keep(2)
        logical :: sp, save_op, save_ch
        s = ''
        select case (nodes(e)%kind)
        case (N_INT, N_REAL)
            s = nodes(e)%name
            ! (.123 as 0.123; 1.5d-3 as 1.5e-3_dp.)
            if (nodes(e)%kind == N_REAL .and. len(s) > 0) then
                if (s(1:1) == '.') s = '0'//s
                if (dp_kinds .and. scan(s, 'dD') > 0 .and. index(s, '_') == 0 .and. .not. in_kind_def) then
                    if (named_dp()) s = dp_literal(s)
                else if (scan(s, 'dD_') == 0 .and. .not. in_kind_def) then
                    ! (A default REAL's huge, tiny, epsilon by name.)
                    nm = model_literal(s, 4, '1.0')
                    if (len(nm) > 0) s = nm
                end if
            end if
        case (N_LOGIC)
            s = merge('.true. ', '.false.', nodes(e)%ival == 1)
            s = trim(s)
            if (len(nodes(e)%name) > 0) s = s//'_'//nodes(e)%name
        case (N_STR)
            s = quoted(nodes(e)%name)
        case (N_BOZ)
            s = nodes(e)%name(1:1)//"'"//nodes(e)%name(2:)//"'"
            if (ann(e)%boz_wrap) then
                ! (Where F2023 gives it the type of its target.)
                nm = kind_used(ann(e)%ty, ann(e)%kind)
                if (len(nm) > 0) s = s//', kind='//nm
                if (ann(e)%ty == TT_INT) then
                    s = 'int('//s//')'
                else
                    s = 'real('//s//')'
                end if
            end if
        case (N_CPLX)
            s = '('//expr_text(nodes(e)%a)//', '//expr_text(nodes(e)%b)//')'
        case (N_NAME)
            s = renamed(nodes(e)%name)
            if (nodes(e)%name == '$nil') s = '.nil.'
            ! (--complex-as-real) An array passed to a function as one of
            ! the other type (only read): its elements' storage as that type.
            if (.not. zarg_plain .and. nzargs > 0) then
                z = find_zarg(nodes(e)%line, nodes(e)%col, nodes(e)%name)
                if (z > 0) then
                    if (zargs(z)%dir == 1) then
                        s = 'transfer('//s//', real(0, kind=kind('//s//')), 2*size('//s//'))'
                    else
                        s = 'transfer('//s//', cmplx(0, 0, kind=kind('//s//')), size('//s//')/2)'
                    end if
                end if
            end if
        case (N_UNARY)
            if (nodes(e)%ival == 1) then
                s = '('//expr_text(nodes(e)%a)//')'
            else if (is_specific(e)) then
                ! (In steps: see N_CALL.)
                args = expr_text(nodes(e)%a)
                s = ann(e)%specific//'('//args//')'
            else if (nodes(e)%op == OP_NOT .and. flipped(nodes(e)%a, s)) then
                ! (.NOT. (x == y) as x /= y.)
                continue
            else
                p = prec(e)
                s = op_text(nodes(e)%op, nodes(e)%name)
                if (nodes(e)%op == OP_DEFINED) s = nodes(e)%name//' '
                if (prec(nodes(e)%a) <= p) then
                    s = s//'('//expr_text(nodes(e)%a)//')'
                else
                    s = s//expr_text(nodes(e)%a)
                end if
            end if
        case (N_BINARY)
            if (is_specific(e)) then
                ! (In steps: see N_CALL.)
                args = expr_text(nodes(e)%a)
                nm = expr_text(nodes(e)%b)
                args = args//', '//nm
                s = ann(e)%specific//'('//args//')'
                return
            end if
            la = nodes(e)%a
            rb = nodes(e)%b
            opx = nodes(e)%op
            ! (A relation with a constant on the left and a variable on the
            ! right, 0.0 < m, written m > 0.0, the same test; not one of a
            ! range, 0.0 < t .and. t < 1.0, two relations of the same
            ! expression: keep_rel.)
            if (.not. keep_relations .and. e /= keep_rel(1) .and. e /= keep_rel(2)) then
                if (flippable(e)) then
                    la = nodes(e)%b
                    rb = nodes(e)%a
                    select case (opx)
                    case (OP_LT); opx = OP_GT
                    case (OP_LE); opx = OP_GE
                    case (OP_GT); opx = OP_LT
                    case (OP_GE); opx = OP_LE
                    end select
                end if
            end if
            saved_keep = keep_rel
            if (opx == OP_AND .or. opx == OP_OR) then
                if (is_relation(la) .and. is_relation(rb)) then
                    if (flippable(la) .or. flippable(rb)) then
                        if (expr_text(variable_side(la)) == expr_text(variable_side(rb))) keep_rel = [la, rb]
                    end if
                end if
            end if
            p = prec(e)
            ! (A product at the top spaced, its factors to the left too.)
            sp = .false.
            if (spaced_products .and. (opx == OP_MUL .or. opx == OP_DIV)) then
                if (in_chain) then
                    sp = .true.
                else if (.not. in_operand) then
                    sp = heavy_product(e)
                end if
            end if
            save_op = in_operand
            save_ch = in_chain
            in_operand = .true.
            in_chain = .false.
            if (prec(la) < p .or. (prec(la) == p .and. (opx == OP_POW .or. p == P_REL))) then
                s = '('//expr_text(la)//')'
            else
                in_chain = sp
                s = expr_text(la)
                in_chain = .false.
            end if
            if (sp) then
                s = s//' '//op_text(opx, nodes(e)%name)//' '
            else
                s = s//op_text(opx, nodes(e)%name)
            end if
            ! (A signed right operand in parentheses, a*(-b), but after a
            ! relational or logical operator, x < -1.0, which allow a sign.)
            if (prec(rb) < p .or. (prec(rb) == p .and. opx /= OP_POW) .or. &
                (nodes(rb)%kind == N_UNARY .and. nodes(rb)%ival /= 1 .and. &
                 nodes(rb)%op /= OP_NOT .and. p > P_REL)) then
                s = s//'('//expr_text(rb)//')'
            else
                s = s//expr_text(rb)
            end if
            in_operand = save_op
            in_chain = save_ch
            keep_rel = saved_keep
        case (N_CALL)
            ! (x(1:n) of an array x(n): x.)
            if (whole_section(e)) then
                s = renamed(nodes(e)%name)
                return
            end if
            ! (PROCEDURE_NAME or SOURCE_FILE with a CONTEXT known at run time:
            ! a choice between two literals.)
            if (e <= size(ann)) then
                if (allocated(ann(e)%env_text)) then
                    x = kid(e, 1)
                    if (nodes(x)%kind == N_KWARG) x = nodes(x)%a
                    s = ann(e)%env_text//expr_text(x)//'))'
                    return
                end if
            end if
            if (dp_kinds .and. nodes(e)%name == 'kind' .and. nkids(e) == 1 .and. .not. in_wrapper) then
                ! (KIND(1d0) as dp; not in a wrapper, which has no USE of
                ! sfort_kinds.)
                if (nodes(kid(e, 1))%kind == N_REAL) then
                    if (scan(nodes(kid(e, 1))%name, 'dD') > 0 .and. index(nodes(kid(e, 1))%name, '_') == 0 .and. &
                        sfort_dp()) then
                        s = kind_used(TT_REAL, 8)
                        return
                    end if
                end if
            end if
            if (nodes(e)%name == 'present') then
                ! (Of the dummy itself, not of its VALUE copy.)
                no_rename = .true.
                s = 'present('//list_text(e)//')'
                no_rename = .false.
            else
                ! (In steps: gfortran garbles a deferred-length function
                ! result concatenated with a recursive call's.)
                nm = renamed(nodes(e)%name)
                if (is_specific(e)) nm = ann(e)%specific
                ! (A constructor of a parameterized type: of its instance,
                ! or with its type parameters as written.)
                if (lower_pdts .and. decl_inst(e) > 0) then
                    nm = insts(decl_inst(e))%key
                else if (nodes(e)%d /= 0) then
                    nm = nm//'('//params_text(nodes(e)%d)//')'
                end if
                args = call_args_text(e)
                s = nm//'('//args//')'
                ! (DBLE(x) is REAL(x, KIND(0D0)); DCMPLX(x, y), CMPLX of that
                ! kind.)
                if (dp_kinds .and. e <= size(ann) .and. (nm == 'dble' .or. nm == 'dcmplx')) then
                    if (ann(e)%callee == CALLEE_INTRINSIC .and. .not. any([(nodes(kid(e, p))%kind == N_KWARG, &
                                                                            p=1, nkids(e))])) then
                        if (nm == 'dble') then
                            s = 'real('//args//', kind='//kind_used(TT_REAL, 8)//')'
                        else
                            s = 'cmplx('//args//', kind='//kind_used(TT_COMPLEX, 8)//')'
                        end if
                    end if
                end if
                ! (A specific name of an intrinsic, obsolescent: its generic.)
                if (.not. keep_specific .and. e <= size(ann)) then
                    if (ann(e)%callee == CALLEE_INTRINSIC) s = generic_call(e, nm, args, s)
                end if
            end if
        case (N_KWARG)
            s = nodes(e)%name//'='//expr_text(nodes(e)%a)
        case (N_MULTI)
            ! @v (F2023): v's elements as subscripts, one by one.
            s = ''
            do p = 1, int(ann(e)%pval)
                if (p > 1) s = s//', '
                x = nodes(e)%a
                if (nodes(x)%kind == N_RANGE) then
                    if (nodes(x)%a /= 0) s = s//part_text(nodes(x)%a, p)
                    s = s//':'
                    if (nodes(x)%b /= 0) s = s//part_text(nodes(x)%b, p)
                    if (nodes(x)%c /= 0) s = s//':'//part_text(nodes(x)%c, p)
                else
                    s = s//part_text(x, p)
                end if
            end do
        case (N_RANGE)
            if (nodes(e)%a /= 0) s = expr_text(nodes(e)%a)
            s = s//':'
            if (nodes(e)%ival == 1) then
                s = s//'*'
            else if (nodes(e)%b /= 0) then
                s = s//expr_text(nodes(e)%b)
            end if
            if (nodes(e)%c /= 0) s = s//':'//expr_text(nodes(e)%c)
        case (N_ARRAY_CONS)
            s = '['
            if (nodes(e)%op == BASE_DERIVED) then
                s = s//nodes(e)%name//' :: '
            else if (nodes(e)%op /= 0) then
                s = s//type_spec(nodes(e)%op, nodes(e)%a, nodes(e)%b, 0, nodes(e)%name)//' :: '
            end if
            s = s//list_text(e)//']'
        case (N_IMPLIED_DO)
            s = '('//list_text(e)//', '//expr_text(nodes(e)%a)//' = '//expr_text(nodes(e)%b)//', '// &
                expr_text(nodes(e)%c)
            if (nodes(e)%d /= 0) s = s//', '//expr_text(nodes(e)%d)
            s = s//')'
        case (N_SUBSTR)
            in_substr = .true.
            s = expr_text(nodes(e)%a)
            in_substr = .false.
            s = s//'('//expr_text(nodes(e)%b)//')'
        case (N_COND)
            if (e <= size(hoist_no)) then
                if (hoist_no(e) > 0) then
                    s = 'sfort_cond'//int_str(int(hoist_no(e), kind=i8))
                    return
                end if
            end if
            s = '('
            do p = 1, nkids(e), 2
                if (p == nkids(e)) then
                    s = s//expr_text(kid(e, p))
                else
                    s = s//expr_text(kid(e, p))//' ? '//expr_text(kid(e, p + 1))//' : '
                end if
            end do
            s = s//')'
        case (N_COMPONENT)
            if (ann(e)%inquiry) then
                s = int_str(ann(e)%pval)
                if (ann(e)%pval < 0) s = '('//s//')'
                return
            end if
            s = expr_text(nodes(e)%a)//'%'//nodes(e)%name
            if (nkids(e) > 0 .or. nodes(e)%ival == -6) s = s//'('//list_text(e)//')'
        case (N_SHAPE)
            s = shape_text(e)
        case default
            s = '?'
        end select
    end function expr_text_of

    !> Whether product e (a * b / c ...) has a factor written in
    !> parentheses or that is a function reference (not an array element).
    logical function heavy_product(e) result(yes)
        integer, value :: e
        integer :: x, p, f
        yes = .false.
        p = prec(e)
        x = e
        do
            f = nodes(x)%b
            if (heavy_factor(f, prec(f) <= p .or. nodes(f)%kind == N_UNARY)) then
                yes = .true.
                return
            end if
            f = nodes(x)%a
            if (nodes(f)%kind == N_BINARY .and. prec(f) == p .and. &
                (nodes(f)%op == OP_MUL .or. nodes(f)%op == OP_DIV)) then
                if (is_specific(f)) then
                    yes = .true.
                    return
                end if
                x = f
                cycle
            end if
            yes = heavy_factor(f, prec(f) < p)
            return
        end do
    contains
        logical function heavy_factor(f, parens) result(h)
            integer, value :: f
            logical, value :: parens
            h = parens
            if (h) return
            if (nodes(f)%kind == N_CALL) h = callee_of(f) /= CALLEE_NONE
        end function heavy_factor
    end function heavy_product

    !> Character literal t, quoted with ', or with " when t has ' and no "
    !> (no doubled quotes to read).
    function quoted(t) result(s)
        character(*), intent(in) :: t
        character(:), allocatable :: s
        integer :: i
        if (index(t, "'") > 0 .and. index(t, '"') == 0) then
            s = '"'//t//'"'
            return
        end if
        s = "'"
        do i = 1, len(t)
            if (t(i:i) == "'") then
                s = s//"''"
            else
                s = s//t(i:i)
            end if
        end do
        s = s//"'"
    end function quoted

    logical function all_translated(root) result(yes)
        integer, value :: root
        integer :: i, u, j
        yes = .true.
        do i = 1, nkids(root)
            u = kid(root, i)
            if (.not. unit_ok(u)) yes = .false.
            if (nodes(u)%kind /= N_MODULE) cycle
            do j = 1, nkids(u)
                if (nodes(kid(u, j))%kind == N_FUNCTION) then
                    if (.not. unit_ok(kid(u, j))) yes = .false.
                end if
            end do
        end do
    end function all_translated

    !> The type parameter values of TYPE(t(...)) or a constructor t(...)(...),
    !> as written: "*" assumed, ":" deferred.
    recursive function params_text(list) result(s)
        integer, value :: list
        character(:), allocatable :: s
        integer :: j, k, v
        s = ''
        do j = 1, nkids(list)
            k = kid(list, j)
            if (j > 1) s = s//', '
            v = k
            if (nodes(k)%kind == N_KWARG) then
                s = s//nodes(k)%name//'='
                v = nodes(k)%a
            end if
            if (nodes(v)%kind == N_RANGE) then
                s = s//trim(merge('*', ':', nodes(v)%ival == 1))
            else
                s = s//expr_text(v)
            end if
        end do
    end function params_text

    ! ------------------------------------------------------------------ conditional expressions
    !> Whether conditional argument c needs a call for each alternative: its
    !> alternatives are all variables, or include .NIL.
    logical function needs_calls(c) result(yes)
        integer, value :: c
        integer :: q, x
        logical :: all_vars
        yes = .false.
        all_vars = .true.
        do q = 2, nkids(c) + 1, 2
            x = kid(c, min(q, nkids(c)))
            if (nodes(x)%kind == N_NAME .and. nodes(x)%name == '$nil') then
                yes = .true.
            else if (.not. (nodes(x)%kind == N_NAME .or. nodes(x)%kind == N_CALL .or. &
                            nodes(x)%kind == N_COMPONENT .or. nodes(x)%kind == N_SUBSTR)) then
                all_vars = .false.
            end if
        end do
        yes = yes .or. all_vars
    end function needs_calls

    !> The conditional expressions of arrays in the assignments, CALLs and
    !> PRINTs of unit u (not its internal procedures): each a temporary.
    recursive subroutine declare_hoists(u)
        integer, value :: u
        integer :: j
        logical :: need_k
        need_k = .false.
        do j = 1, nkids(u)
            call scan_stmt(kid(u, j))
        end do
        if (need_k) call put('integer :: sfort_k')
    contains
        !> For declare_hoists: the conditional expressions of arrays in statement
        !> st (and the statements of its blocks), each given a temporary.
        recursive subroutine scan_stmt(st)
            integer, value :: st
            integer :: q, a
            select case (nodes(st)%kind)
            case (N_ASSIGN)
                call scan_copies(nodes(st)%a)
                call scan_copies(nodes(st)%b)
                call scan_expr(nodes(st)%a)
                if (cond_assigned(st)) then
                    ! (x = (c ? a : b): an IF construct assigning x in each
                    ! branch, hoist_no -1; conditionals in a and b, as others.)
                    a = nodes(st)%b
                    do q = 1, nkids(a)
                        call scan_expr(kid(a, q))
                    end do
                    hoist_no(a) = -1
                else
                    call scan_expr(nodes(st)%b)
                end if
            case (N_PRINT)
                do q = 1, nkids(st)
                    call scan_copies(kid(st, q))
                    call scan_expr(kid(st, q))
                end do
                if (ann(st)%at_lower) then
                    ! (Each CHARACTER array item, packed into a temporary; a
                    ! variable of rank 1 is indexed itself, at_no -1.)
                    do q = 1, nkids(st)
                        a = kid(st, q)
                        if (nodes(a)%kind == N_IMPLIED_DO) cycle
                        if (ann(a)%ty /= TT_CHAR .or. ann(a)%rank == 0) cycle
                        need_k = .true.
                        if (nodes(a)%kind == N_NAME .and. ann(a)%rank == 1) then
                            at_no(a) = -1
                            cycle
                        end if
                        nhoist = nhoist + 1
                        at_no(a) = nhoist
                        need_k = .true.
                        call put('character(len=:), allocatable :: sfort_items'//int_str(int(nhoist, kind=i8))//'(:)')
                    end do
                end if
            case (N_CALL_STMT)
                do q = 1, nkids(st)
                    a = kid(st, q)
                    if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
                    if (nodes(a)%kind == N_COND) then
                        ! (Lowered to a call per alternative: its alternatives only.)
                        if (needs_calls(a)) then
                            call scan_kids(a)
                            cycle
                        end if
                    end if
                    call scan_expr(a)
                end do
                ! (Arguments passed in a copy: copy_no; of the function
                ! references among them too.)
                do q = 1, nkids(st)
                    call scan_copies(kid(st, q))
                end do
                do q = 1, nkids(st)
                    a = kid(st, q)
                    if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
                    if (a <= 0 .or. a > size(copy_no)) cycle
                    if (copy_no(a) /= 0) cycle
                    block
                        type(tinfo_t) :: ct
                        if (.not. copy_arg(st, q, ct)) cycle
                        nhoist = nhoist + 1
                        copy_no(a) = nhoist
                        call put(type_text(ct)//' :: sfort_copy'//int_str(int(nhoist, kind=i8)))
                    end block
                end do
            case (N_IF, N_WHERE, N_SELECT, N_DO, N_DO_WHILE, N_DO_FOREVER, N_BLOCK, N_DO_CONCURRENT, N_FORALL, &
                  N_ARM, N_CASE)
                do q = 1, nkids(st)
                    call scan_stmt(kid(st, q))
                end do
            end select
        end subroutine scan_stmt

        recursive subroutine scan_kids(x)
            integer, value :: x
            integer :: q
            do q = 1, nkids(x)
                call scan_expr(kid(x, q))
            end do
        end subroutine scan_kids

        !> For declare_hoists: the arguments of the function references in
        !> expression x passed in a copy (copy_arg), each given one, not in
        !> an implied DO (which may call the function again).
        recursive subroutine scan_copies(x)
            integer, value :: x
            integer :: q, v
            type(tinfo_t) :: ct
            if (x <= 0) return
            select case (nodes(x)%kind)
            case (N_INT, N_REAL, N_STR, N_LOGIC, N_BOZ, N_NAME, N_IMPLIED_DO)
                return
            end select
            if (nodes(x)%kind == N_CALL) then
                do q = 1, nkids(x)
                    v = kid(x, q)
                    if (nodes(v)%kind == N_KWARG) v = nodes(v)%a
                    if (v <= 0 .or. v > size(copy_no)) cycle
                    if (copy_no(v) /= 0) cycle
                    if (.not. copy_arg(x, q, ct)) cycle
                    nhoist = nhoist + 1
                    copy_no(v) = nhoist
                    call put(type_text(ct)//' :: sfort_copy'//int_str(int(nhoist, kind=i8)))
                end do
            end if
            call scan_copies(nodes(x)%a)
            call scan_copies(nodes(x)%b)
            if (nodes(x)%kind == N_RANGE) call scan_copies(nodes(x)%c)
            do q = 1, nkids(x)
                call scan_copies(kid(x, q))
            end do
        end subroutine scan_copies

        !> For declare_hoists: the conditional expressions of arrays in expression
        !> x, each given a temporary.
        recursive subroutine scan_expr(x)
            integer, value :: x
            integer :: q
            character(:), allocatable :: shp
            if (x == 0) return
            select case (nodes(x)%kind)
            case (N_INT, N_REAL, N_STR, N_LOGIC, N_BOZ, N_NAME)
                return
            end select
            call scan_expr(nodes(x)%a)
            call scan_expr(nodes(x)%b)
            if (nodes(x)%kind == N_RANGE .or. nodes(x)%kind == N_IMPLIED_DO) call scan_expr(nodes(x)%c)
            do q = 1, nkids(x)
                call scan_expr(kid(x, q))
            end do
            if (nodes(x)%kind /= N_COND) return
            nhoist = nhoist + 1
            hoist_no(x) = nhoist
            if (ann(x)%rank == 0) then
                ! (A scalar too: gfortran 17's own conditional expressions
                ! are new, and crash on some, such as print *, (c ? -a : a).)
                if (ann(x)%ty == TT_CHAR) then
                    call put('character(len=:), allocatable :: sfort_cond'//int_str(int(nhoist, kind=i8)))
                else
                    call put(type_text(ann(x))//' :: sfort_cond'//int_str(int(nhoist, kind=i8)))
                end if
                return
            end if
            shp = repeat(':, ', ann(x)%rank)
            shp = shp(1:len(shp) - 2)
            call put(type_text(ann(x))//', allocatable :: sfort_cond'//int_str(int(nhoist, kind=i8))//'('//shp//')')
        end subroutine scan_expr
    end subroutine declare_hoists

    !> The type-spec of t for a declaration the backend adds to the unit being
    !> written (cur_u), its kind spelled as kind_text gives it.
    function type_text(t) result(s)
        type(tinfo_t), intent(in) :: t
        character(:), allocatable :: s, iso
        if (t%ty == TT_CHAR) then
            s = 'character(len=:)'
            return
        end if
        s = decl_type_text(t, cur_u, iso)
        call need_iso(iso)
    end function type_text

    !> Kind k of type ty as written in the unit being written ('' for the
    !> default kind).
    function kind_used(ty, k) result(s)
        integer, value :: ty, k
        character(:), allocatable :: s, iso
        s = kind_text(ty, k, cur_u, iso)
        call need_iso(iso)
    end function kind_used

    !> The ISO_FORTRAN_ENV constant nm ('' for none) is used by the unit
    !> being written.
    subroutine need_iso(nm)
        character(*), intent(in) :: nm
        integer :: c
        if (len(nm) == 0) return
        ! ("module:name": the kind dp of sfort_kinds, kind_text.)
        c = index(nm, ':')
        if (c > 0) then
            kinds_used = .true.
            call need_use(nm(1:c - 1), nm(c + 1:))
            return
        end if
        call need_use('iso_fortran_env', nm)
    end subroutine need_iso

    !> Entity nm of module md is used by the unit being written: a USE of it
    !> is added, unless the unit or a host has one.
    subroutine need_use(md, nm)
        character(*), intent(in) :: md, nm
        if (.not. allocated(use_need)) use_need = '|'
        if (.not. allocated(use_seen)) use_seen = '|'
        if (index(use_seen, '|'//md//':'//nm//'|') > 0 .or. index(use_seen, '|'//md//':*|') > 0) return
        if (index(use_need, '|'//md//':'//nm//'|') == 0) use_need = use_need//md//':'//nm//'|'
    end subroutine need_use

    !> Before statement st: its conditional expressions of arrays, innermost
    !> first, each into its temporary.
    !> (--complex-as-real) Whether an actual argument of a call was passed
    !> as an array of the other type.
    logical function any_zarg(vals) result(yes)
        integer, intent(in) :: vals(:)
        integer :: q
        yes = .false.
        do q = 1, size(vals)
            if (nodes(vals(q))%kind /= N_NAME) cycle
            if (find_zarg(nodes(vals(q))%line, nodes(vals(q))%col, nodes(vals(q))%name) > 0) yes = .true.
        end do
    end function any_zarg

    !> (--complex-as-real) CALL name(args) where COMPLEX arrays are passed
    !> as REAL ones (or the reverse), as standard Fortran: in a BLOCK, each
    !> such array copied into a temporary of the dummy's type (real and
    !> imaginary parts in turn, in array element order), passed, and
    !> copied back.
    recursive subroutine emit_zarg_call(name, kws, vals, lb)
        character(*), intent(in) :: name, lb
        type(str_t), intent(in) :: kws(:)
        integer, intent(in) :: vals(:)
        integer, allocatable :: v2(:)
        integer :: q, z, n
        character(:), allocatable :: a, t, w
        v2 = vals
        zarg_plain = .true.
        call put(lb//'block')
        depth = depth + 1
        n = 0
        do q = 1, size(vals)
            if (nodes(vals(q))%kind /= N_NAME) cycle
            z = find_zarg(nodes(vals(q))%line, nodes(vals(q))%col, nodes(vals(q))%name)
            if (z == 0) cycle
            n = n + 1
            a = expr_text(vals(q))
            t = 'sfort_cr'//int_str(int(n, kind=i8))
            if (zargs(z)%dir == 1) then
                call put('real(kind('//a//')) :: '//t//'(2*size('//a//'))')
            else
                call put('real(kind('//a//')) :: '//t//'r(size('//a//'))')
                call put('complex(kind('//a//')) :: '//t//'(size('//a//')/2)')
            end if
            v2(q) = new_node(N_NAME, nodes(vals(q))%line, nodes(vals(q))%col)
            nodes(v2(q))%name = t
        end do
        n = 0
        do q = 1, size(vals)
            if (v2(q) == vals(q)) cycle
            z = find_zarg(nodes(vals(q))%line, nodes(vals(q))%col, nodes(vals(q))%name)
            n = n + 1
            a = expr_text(vals(q))
            t = 'sfort_cr'//int_str(int(n, kind=i8))
            if (zargs(z)%dir == 1) then
                call put(t//'(1::2) = real(pack('//a//', .true.))')
                call put(t//'(2::2) = aimag(pack('//a//', .true.))')
            else
                w = t//'r'
                call put(w//' = pack('//a//', .true.)')
                call put(t//' = cmplx('//w//'(1:2*size('//t//'):2), '//w//'(2:2*size('//t//'):2), kind=kind('//a//'))')
            end if
        end do
        call emit_call(name, kws, v2, '')
        n = 0
        do q = 1, size(vals)
            if (v2(q) == vals(q)) cycle
            z = find_zarg(nodes(vals(q))%line, nodes(vals(q))%col, nodes(vals(q))%name)
            n = n + 1
            if (.not. zargs(z)%back) cycle
            a = expr_text(vals(q))
            t = 'sfort_cr'//int_str(int(n, kind=i8))
            if (zargs(z)%dir == 1) then
                call put(a//' = reshape(cmplx('//t//'(1::2), '//t//'(2::2), kind=kind('//a//')), shape('//a//'))')
            else
                w = t//'r'
                call put(w//'(1:2*size('//t//'):2) = real('//t//')')
                call put(w//'(2:2*size('//t//'):2) = aimag('//t//')')
                call put(a//' = reshape('//w//', shape('//a//'))')
            end if
        end do
        depth = depth - 1
        call put('end block')
        zarg_plain = .false.
    end subroutine emit_zarg_call

    !> The Fortran backend: before statement st (label lb on the first line),
    !> each conditional expression of arrays in it (see declare_hoists) computed
    !> into its temporary sfort_cN by an IF construct.
    !> The copies statement st's function references pass (copy_no,
    !> scan_copies), assigned before it, the first with its label lb,
    !> which it then no longer has.
    subroutine emit_copies(st, lb)
        integer, value :: st
        character(:), allocatable, intent(inout) :: lb
        select case (nodes(st)%kind)
        case (N_ASSIGN)
            call walk(nodes(st)%a)
            call walk(nodes(st)%b)
        case (N_PRINT, N_CALL_STMT)
            call walk_kids(st)
        end select
    contains
        recursive subroutine walk_kids(x)
            integer, value :: x
            integer :: q
            do q = 1, nkids(x)
                call walk(kid(x, q))
            end do
        end subroutine walk_kids

        recursive subroutine walk(x)
            integer, value :: x
            integer :: q, v
            if (x <= 0) return
            if (nodes(x)%kind == N_KWARG) then
                call walk(nodes(x)%a)
                return
            end if
            select case (nodes(x)%kind)
            case (N_INT, N_REAL, N_STR, N_LOGIC, N_BOZ, N_NAME, N_IMPLIED_DO)
                return
            end select
            if (nodes(x)%kind == N_CALL) then
                do q = 1, nkids(x)
                    v = kid(x, q)
                    if (nodes(v)%kind == N_KWARG) v = nodes(v)%a
                    if (v <= 0 .or. v > size(copy_no)) cycle
                    if (copy_no(v) <= 0) cycle
                    call put(lb//'sfort_copy'//int_str(int(copy_no(v), kind=i8))//' = '//copy_value(v))
                    lb = ''
                end do
            end if
            call walk(nodes(x)%a)
            call walk(nodes(x)%b)
            if (nodes(x)%kind == N_RANGE) call walk(nodes(x)%c)
            call walk_kids(x)
        end subroutine walk
    end subroutine emit_copies

    !> The text of argument v that is passed in a copy (copy_no), the value
    !> the copy is given.
    function copy_value(v) result(s)
        integer, value :: v
        character(:), allocatable :: s
        integer :: k
        k = copy_no(v)
        copy_no(v) = 0
        s = expr_text(v)
        copy_no(v) = k
    end function copy_value

    recursive subroutine emit_hoists(st, lb)
        integer, value :: st
        character(*), intent(in) :: lb
        logical :: first
        first = .true.
        call walk(nodes(st)%a)
        call walk(nodes(st)%b)
        call walk_kids(st)
    contains
        recursive subroutine walk_kids(x)
            integer, value :: x
            integer :: q
            do q = 1, nkids(x)
                call walk(kid(x, q))
            end do
        end subroutine walk_kids

        recursive subroutine walk(x)
            integer, value :: x
            integer :: q
            character(:), allocatable :: nm
            if (x == 0) return
            if (nodes(st)%kind == N_PRINT .and. (x == nodes(st)%a .or. x == nodes(st)%b)) return
            select case (nodes(x)%kind)
            case (N_INT, N_REAL, N_STR, N_LOGIC, N_BOZ, N_NAME)
                return
            end select
            call walk(nodes(x)%a)
            call walk(nodes(x)%b)
            if (nodes(x)%kind == N_RANGE .or. nodes(x)%kind == N_IMPLIED_DO) call walk(nodes(x)%c)
            call walk_kids(x)
            if (nodes(x)%kind /= N_COND .or. x > size(hoist_no)) return
            if (hoist_no(x) == 0) return
            if (hoist_no(x) > 0) then
                nm = 'sfort_cond'//int_str(int(hoist_no(x), kind=i8))
            else
                ! (The whole right side of assignment st: its variable.)
                nm = expr_text(nodes(st)%a)
            end if
            do q = 1, nkids(x), 2
                if (q == nkids(x)) then
                    call put('else')
                else if (q == 1) then
                    call put(label()//'if ('//cond_text(kid(x, q))//') then')
                else
                    call put('else if ('//cond_text(kid(x, q))//') then')
                end if
                depth = depth + 1
                call put(nm//' = '//expr_text(kid(x, min(q + 1, nkids(x)))))
                depth = depth - 1
            end do
            call put('end if')
        end subroutine walk

        function label() result(s)
            character(:), allocatable :: s
            s = ''
            if (first) s = lb
            first = .false.
        end function label
    end subroutine emit_hoists

    !> Whether assignment st's right side is a conditional expression as a
    !> whole, which the backend writes as an IF construct assigning the
    !> variable in each branch (no temporary).
    logical function cond_assigned(st) result(yes)
        integer, value :: st
        integer :: b
        yes = .false.
        if (nodes(st)%kind /= N_ASSIGN) return
        b = nodes(st)%b
        if (b <= 0 .or. b > size(hoist_no)) return
        if (nodes(b)%kind /= N_COND) return
        if (has_moves(b)) return
        yes = .true.
    end function cond_assigned

    !> CALL name(args) (keywords kws, '' for positional): a conditional
    !> argument that needs it gives an IF construct with a call for each
    !> alternative (.NIL.: the argument left out).
    recursive subroutine emit_call(name, kws, vals, lb)
        character(*), intent(in) :: name
        type(str_t), intent(in) :: kws(:)
        integer, intent(in) :: vals(:)
        character(*), intent(in) :: lb
        integer :: j, q, c, nk, x
        character(:), allocatable :: s
        integer, allocatable :: v2(:)
        type(str_t), allocatable :: k2(:)
        logical :: keep(size(vals))
        do j = 1, size(vals)
            c = vals(j)
            if (nodes(c)%kind /= N_COND) cycle
            if (.not. needs_calls(c)) cycle
            nk = nkids(c)
            do q = 1, nk, 2
                if (q == nk) then
                    call put('else')
                else if (q == 1) then
                    call put(lb//'if ('//cond_text(kid(c, q))//') then')
                else
                    call put('else if ('//cond_text(kid(c, q))//') then')
                end if
                x = kid(c, min(q + 1, nk))
                keep = .true.
                if (nodes(x)%kind == N_NAME .and. nodes(x)%name == '$nil') keep(j) = .false.
                v2 = pack(vals, keep)
                k2 = pack(kws, keep)
                if (keep(j)) v2(j) = x
                depth = depth + 1
                call emit_call(name, k2, v2, '')
                depth = depth - 1
            end do
            call put('end if')
            return
        end do
        s = ''
        do j = 1, size(vals)
            if (j > 1) s = s//', '
            if (len(kws(j)%s) > 0) s = s//kws(j)%s//'='
            s = s//expr_text(vals(j))
        end do
        call put(lb//'call '//name//'('//s//')')
    end subroutine emit_call

    ! ------------------------------------------------------------------ F2023 intrinsics
    !> Whether node n's subtree has a CALL of an intrinsic that the backend
    !> supplies (TOKENIZE, which gfortran does not have yet).
    recursive logical function helper_calls(n) result(yes)
        integer, value :: n
        integer :: j
        yes = .false.
        if (n <= 0) return
        if (nodes(n)%kind == N_CALL_STMT) then
            yes = ann(n)%helper
            return
        end if
        ! (Statements are kids of their units and blocks; fields a, b and c
        ! are expressions, or refer elsewhere.)
        do j = 1, nkids(n)
            if (yes) return
            yes = helper_calls(kid(n, j))
        end do
    end function helper_calls

    !> The module of TOKENIZE (F2023), as sfort runs it: a generic
    !> sfort_tokenize for its two forms, the positions found with SCAN (each
    !> character of SET delimits a token, so n delimiters give n + 1 tokens,
    !> empty ones included).
    subroutine emit_helper_module()
        integer :: k
        character(:), allocatable :: kc
        call put('! TOKENIZE (F2023), which gfortran does not have yet.')
        call put('module sfort_f2023')
        depth = depth + 1
        call put('use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64')
        call put(inone(0))
        call put('private')
        call put('public :: sfort_tokenize')
        call put('interface sfort_tokenize')
        depth = depth + 1
        call put('module procedure sfort_tokenize_tokens, sfort_tokenize_int8, sfort_tokenize_int16, '// &
                 'sfort_tokenize_int32, sfort_tokenize_int64')
        depth = depth - 1
        call put('end interface sfort_tokenize')
        depth = depth - 1
        call put('contains')
        depth = depth + 1
        call put('pure subroutine sfort_positions(string, set, first, last)')
        depth = depth + 1
        call put('character(*), intent(in) :: string, set')
        call put('integer, allocatable, intent(out) :: first(:), last(:)')
        call put('integer :: i, n')
        call put('n = 1')
        call put('do i = 1, len(string)')
        call put('    if (scan(string(i:i), set) > 0) n = n + 1')
        call put('end do')
        call put('allocate (first(n), last(n))')
        call put('first(1) = 1')
        call put('n = 1')
        call put('do i = 1, len(string)')
        call put('    if (scan(string(i:i), set) == 0) cycle')
        call put('    last(n) = i - 1')
        call put('    n = n + 1')
        call put('    first(n) = i + 1')
        call put('end do')
        call put('last(n) = len(string)')
        depth = depth - 1
        call put('end subroutine sfort_positions')
        call put_blank()
        call put('pure subroutine sfort_tokenize_tokens(string, set, tokens, separator)')
        depth = depth + 1
        call put('character(*), intent(in) :: string, set')
        call put('character(:), allocatable, intent(out) :: tokens(:)')
        call put('character(:), allocatable, intent(out), optional :: separator(:)')
        call put('integer, allocatable :: first(:), last(:)')
        call put('integer :: i')
        call put('call sfort_positions(string, set, first, last)')
        call put('allocate (character(maxval(last - first + 1)) :: tokens(size(first)))')
        call put('do i = 1, size(first)')
        call put('    tokens(i) = string(first(i):last(i))')
        call put('end do')
        call put('if (present(separator)) then')
        call put('    allocate (character(1) :: separator(size(first) - 1))')
        call put('    do i = 1, size(separator)')
        call put('        separator(i) = string(last(i) + 1:last(i) + 1)')
        call put('    end do')
        call put('end if')
        depth = depth - 1
        call put('end subroutine sfort_tokenize_tokens')
        do k = 1, 4
            kc = 'int'//int_str(int(8*2**(k - 1), kind=i8))
            call put_blank()
            call put('pure subroutine sfort_tokenize_'//kc//'(string, set, first, last)')
            depth = depth + 1
            call put('character(*), intent(in) :: string, set')
            call put('integer(kind='//kc//'), allocatable, intent(out) :: first(:), last(:)')
            call put('integer, allocatable :: f(:), l(:)')
            call put('call sfort_positions(string, set, f, l)')
            call put('first = f')
            call put('last = l')
            depth = depth - 1
            call put('end subroutine sfort_tokenize_'//kc)
        end do
        depth = depth - 1
        call put('end module sfort_f2023')
    end subroutine emit_helper_module

    ! ------------------------------------------------------------------ enumeration types
    !> The enumeration types of the translated units, each with its module's
    !> name and the unit that declares it (where the module is used).
    subroutine find_enums(root)
        integer, value :: root
        integer :: i, u, j
        nenum = 0
        if (allocated(enum_node)) deallocate (enum_node, enum_host, enum_mod)
        allocate (enum_node(16), enum_host(16), enum_mod(16))
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_MODULE) then
                if (unit_ok(u)) call scan_unit(u)
                do j = 1, nkids(u)
                    if (nodes(kid(u, j))%kind == N_FUNCTION) then
                        if (unit_ok(kid(u, j)) .and. unit_ok(u)) call scan_unit(kid(u, j))
                    end if
                end do
            else if (unit_ok(u)) then
                call scan_unit(u)
            end if
        end do
    contains
        recursive subroutine scan_unit(v)
            integer, value :: v
            integer :: k, c, m
            character(:), allocatable :: nm
            do k = 1, nkids(v)
                c = kid(v, k)
                if (nodes(c)%kind == N_CONTAINS) then
                    do m = 1, nkids(c)
                        call scan_unit(kid(c, m))
                    end do
                else if (nodes(c)%kind == N_ENUM_TYPE) then
                    if (nenum == size(enum_node)) call grow()
                    nenum = nenum + 1
                    enum_node(nenum) = c
                    enum_host(nenum) = v
                    nm = 'sfort_enum_'//nodes(c)%name
                    do m = 1, nenum - 1
                        if (enum_mod(m)%s == nm) nm = nm//'_'//int_str(int(nenum, kind=i8))
                    end do
                    enum_mod(nenum)%s = nm
                end if
            end do
        end subroutine scan_unit
        subroutine grow()
            integer, allocatable :: t1(:), t2(:)
            type(str_t), allocatable :: t3(:)
            allocate (t1(2*nenum), t2(2*nenum), t3(2*nenum))
            t1(1:nenum) = enum_node(1:nenum)
            t2(1:nenum) = enum_host(1:nenum)
            t3(1:nenum) = enum_mod(1:nenum)
            call move_alloc(t1, enum_node)
            call move_alloc(t2, enum_host)
            call move_alloc(t3, enum_mod)
        end subroutine grow
    end subroutine find_enums

    !> The module of enumeration type k: a derived type of one INTEGER
    !> component (the ordinal), its enumerators as constants (and their
    !> ordinals, sfort_ord_<enumerator>, for SELECT CASE), and generic INT,
    !> HUGE, NEXT, PREVIOUS and relational operators.
    subroutine emit_enum_module(k)
        integer, value :: k
        integer :: e, j, n
        character(:), allocatable :: t, list, nn, first, last, ords
        character(2), parameter :: rel_name(6) = ['eq', 'ne', 'lt', 'le', 'gt', 'ge']
        character(2), parameter :: rel_op(6) = ['==', '/=', '< ', '<=', '> ', '>=']
        e = enum_node(k)
        t = nodes(e)%name
        n = nkids(e)
        nn = int_str(int(n, kind=i8))
        first = 'sfort_ord_'//nodes(kid(e, 1))%name
        last = 'sfort_ord_'//nodes(kid(e, n))%name
        ords = ''
        do j = 1, n
            if (j > 1) ords = ords//', '
            ords = ords//'sfort_ord_'//nodes(kid(e, j))%name
        end do
        call put('! The enumeration type '//t//' (F2023), as a derived type.')
        call put('module '//enum_mod(k)%s)
        depth = depth + 1
        call put(inone(0))
        call put('private')
        list = t
        do j = 1, n
            list = list//', '//nodes(kid(e, j))%name
        end do
        call put('public :: '//list)
        call put('public :: '//ords)
        call put('public :: int, huge, next, previous, operator(==), operator(/=), operator(<), operator(<=), '// &
                 'operator(>), operator(>=)')
        call put('type :: '//t)
        call put('    integer :: sfort_ord')
        call put('end type '//t)
        do j = 1, n
            call put('integer, parameter :: sfort_ord_'//nodes(kid(e, j))%name//' = '//int_str(int(j, kind=i8)))
        end do
        do j = 1, n
            call put('type('//t//'), parameter :: '//nodes(kid(e, j))%name//' = '//t//'(sfort_ord_'// &
                     nodes(kid(e, j))%name//')')
        end do
        call put('interface int')
        call put('    module procedure sfort_int')
        call put('end interface')
        call put('interface huge')
        call put('    module procedure sfort_huge')
        call put('end interface')
        call put('interface next')
        call put('    module procedure sfort_next, sfort_next_stat')
        call put('end interface')
        call put('interface previous')
        call put('    module procedure sfort_previous, sfort_previous_stat')
        call put('end interface')
        do j = 1, 6
            call put('interface operator('//trim(rel_op(j))//')')
            call put('    module procedure sfort_'//rel_name(j))
            call put('end interface')
        end do
        depth = depth - 1
        call put('contains')
        depth = depth + 1
        call put('elemental integer function sfort_int(a)')
        call put('    type('//t//'), intent(in) :: a')
        call put('    sfort_int = a%sfort_ord')
        call put('end function sfort_int')
        call put('pure type('//t//') function sfort_huge(x)')
        call put('    type('//t//'), intent(in) :: x(..)')
        call put('    sfort_huge = '//t//'('//last//')')
        call put('end function sfort_huge')
        call step('next', '<', last, '+', 'last ')
        call step('previous', '>', first, '-', 'first')
        do j = 1, 6
            call put('elemental logical function sfort_'//rel_name(j)//'(a, b)')
            call put('    type('//t//'), intent(in) :: a, b')
            call put('    sfort_'//rel_name(j)//' = a%sfort_ord '//trim(rel_op(j))//' b%sfort_ord')
            call put('end function sfort_'//rel_name(j))
        end do
        depth = depth - 1
        call put('end module '//enum_mod(k)%s)
    contains
        !> NEXT or PREVIOUS: the neighbour, or at the end an error, or with
        !> STAT the same enumerator and STAT=1, as in sfort. (The form with
        !> STAT is impure, since it defines an argument; the other stays pure.)
        subroutine step(what, cmp, limit, sign, which)
            character(*), intent(in) :: what, cmp, limit, sign, which
            call put('elemental type('//t//') function sfort_'//what//'(a)')
            call put('    type('//t//'), intent(in) :: a')
            call put('    if (a%sfort_ord '//cmp//' '//limit//') then')
            call put('        sfort_'//what//' = '//t//'(a%sfort_ord '//sign//' 1)')
            call put('    else')
            call put("        error stop '"//upper_word(what)//' of the '//trim(which)//" enumerator of its type'")
            call put('    end if')
            call put('end function sfort_'//what)
            call put('impure elemental type('//t//') function sfort_'//what//'_stat(a, stat)')
            call put('    type('//t//'), intent(in) :: a')
            call put('    integer, intent(out) :: stat')
            call put('    sfort_'//what//'_stat = a')
            call put('    stat = 1')
            call put('    if (a%sfort_ord '//cmp//' '//limit//') then')
            call put('        sfort_'//what//'_stat = '//t//'(a%sfort_ord '//sign//' 1)')
            call put('        stat = 0')
            call put('    end if')
            call put('end function sfort_'//what//'_stat')
        end subroutine step
    end subroutine emit_enum_module

    function upper_word(w) result(u)
        character(*), intent(in) :: w
        character(len(w)) :: u
        integer :: i
        u = w
        do i = 1, len(w)
            if (w(i:i) >= 'a' .and. w(i:i) <= 'z') u(i:i) = achar(iachar(w(i:i)) - 32)
        end do
    end function upper_word

    !> CASE values of an enumeration: the enumerators' ordinals, by the names
    !> their module gives them (sfort_ord_<enumerator>, as the type defines
    !> it, used from that module where the unit does not use it whole).
    function ordinals_text(list) result(s)
        integer, value :: list
        character(:), allocatable :: s
        integer :: j, v
        s = ''
        do j = 1, nkids(list)
            v = kid(list, j)
            if (j > 1) s = s//', '
            if (nodes(v)%kind == N_RANGE) then
                if (nodes(v)%a /= 0) s = s//ordinal_name(nodes(v)%a)
                s = s//':'
                if (nodes(v)%b /= 0) s = s//ordinal_name(nodes(v)%b)
            else
                s = s//ordinal_name(v)
            end if
        end do
    contains
        !> The ordinal of enumerator x by name, or as a number where its type's
        !> definition is not found.
        function ordinal_name(x) result(r)
            integer, value :: x
            character(:), allocatable :: r
            integer :: k, e
            r = int_str(int(ann(x)%ord, kind=i8))
            if (.not. allocated(ann(x)%dt)) return
            do k = 1, nenum
                e = enum_node(k)
                if (nodes(e)%name /= ann(x)%dt) cycle
                if (ann(x)%ord < 1 .or. ann(x)%ord > nkids(e)) return
                r = 'sfort_ord_'//nodes(kid(e, ann(x)%ord))%name
                call need_use(enum_mod(k)%s, r)
                return
            end do
        end function ordinal_name
    end function ordinals_text

    ! ------------------------------------------------------------------ VALUE arrays
    integer function entity_rank(st, e) result(r)
        integer, value :: st, e
        r = 0
        if (nodes(e)%b /= 0) then
            r = nkids(nodes(e)%b)
        else if (nodes(st)%b /= 0) then
            r = nkids(nodes(st)%b)
        end if
    end function entity_rank

    logical function has_value_array(st) result(yes)
        integer, value :: st
        integer :: j
        yes = .false.
        if (iand(nodes(st)%ival, int(DECL_VALUE, kind=i8)) == 0) return
        do j = 1, nkids(st)
            if (entity_rank(st, kid(st, j)) > 0) yes = .true.
        end do
    end function has_value_array

    !> The VALUE array dummies of procedure f, pushed (inactive until its
    !> executable part starts).
    subroutine find_value_arrays(f)
        integer, value :: f
        integer :: j, k, st
        integer, allocatable :: t1(:), t2(:)
        logical, allocatable :: t3(:)
        do j = 1, nkids(f)
            st = kid(f, j)
            if (nodes(st)%kind /= N_DECL) cycle
            if (.not. has_value_array(st)) cycle
            do k = 1, nkids(st)
                if (entity_rank(st, kid(st, k)) == 0) cycle
                if (nval == size(val_decl)) then
                    allocate (t1(2*nval), t2(2*nval), t3(2*nval))
                    t1(1:nval) = val_decl(1:nval)
                    t2(1:nval) = val_ent(1:nval)
                    t3(1:nval) = val_active(1:nval)
                    call move_alloc(t1, val_decl)
                    call move_alloc(t2, val_ent)
                    call move_alloc(t3, val_active)
                end if
                nval = nval + 1
                val_decl(nval) = st
                val_ent(nval) = kid(st, k)
                val_active(nval) = .false.
            end do
        end do
    end subroutine find_value_arrays

    !> Where the executable part starts: the local copies of the VALUE arrays
    !> pushed but not yet active (those of this procedure), which its
    !> statements then use.
    subroutine start_execution()
        integer :: i, st, e, sh, j
        character(:), allocatable :: nm, ts, shp, cp
        logical :: assumed
        do i = 1, nval
            if (val_active(i)) cycle
            st = val_decl(i)
            e = val_ent(i)
            nm = nodes(e)%name
            sh = nodes(e)%b
            if (sh == 0) sh = nodes(st)%b
            assumed = .false.
            do j = 1, nkids(sh)
                if (nodes(kid(sh, j))%kind == N_RANGE) then
                    if (nodes(kid(sh, j))%b == 0 .and. nodes(kid(sh, j))%ival /= 1) assumed = .true.
                end if
            end do
            ts = type_spec(nodes(st)%op, nodes(st)%a, nodes(st)%c, int(nodes(st)%ival), nodes(st)%name)
            j = index(ts, 'len=*')
            if (j > 0) ts = ts(1:j + 3)//'len('//nm//')'//ts(j + 5:)
            if (assumed) then
                shp = repeat(':, ', nkids(sh))
                shp = shp(1:len(shp) - 2)
                call put(ts//', allocatable :: sfort_'//nm//'('//shp//')')
            else
                call put(ts//' :: sfort_'//nm//'('//shape_text(sh)//')')
            end if
        end do
        do i = 1, nval
            if (val_active(i)) cycle
            st = val_decl(i)
            nm = nodes(val_ent(i))%name
            sh = nodes(val_ent(i))%b
            if (sh == 0) sh = nodes(st)%b
            assumed = .false.
            do j = 1, nkids(sh)
                if (nodes(kid(sh, j))%kind == N_RANGE) then
                    if (nodes(kid(sh, j))%b == 0 .and. nodes(kid(sh, j))%ival /= 1) assumed = .true.
                end if
            end do
            if (assumed) then
                cp = 'allocate (sfort_'//nm//', source='//nm//')'
            else
                cp = 'sfort_'//nm//' = '//nm
            end if
            if (iand(nodes(st)%ival, int(DECL_OPTIONAL, kind=i8)) /= 0) cp = 'if (present('//nm//')) '//cp
            call put(cp)
            val_active(i) = .true.
        end do
    end subroutine start_execution

    !> The scalars of unit u that EQUIVALENCE makes second names of another
    !> variable or array element (constant subscripts) of the same type and
    !> length, which are written as associate names instead (alias_name):
    !> groups of two, the alias a variable of the unit that is not a dummy,
    !> in COMMON, a NAMELIST or DATA, nor named in the specification part
    !> (a statement function, a bound) or another EQUIVALENCE group.
    subroutine find_aliases(u)
        integer, value :: u
        integer :: q, g, grp, w
        type(str_t) :: tx
        aliases_open = .false.
        allocate (alias_name(0), alias_text(0), alias_group(0))
        do q = 1, nkids(u)
            if (nodes(kid(u, q))%kind /= N_EQUIV) cycle
            do g = 1, nkids(kid(u, q))
                grp = kid(kid(u, q), g)
                if (nkids(grp) /= 2) cycle
                do w = 1, 2
                    if (candidate(kid(grp, w), kid(grp, 3 - w), grp)) then
                        alias_name = [alias_name, str_t(nodes(kid(grp, w))%name)]
                        ! (Through a variable: gfortran 17 fails on the call
                        ! in the constructor.)
                        tx%s = expr_text(kid(grp, 3 - w))
                        alias_text = [alias_text, tx]
                        alias_group = [alias_group, grp]
                        exit
                    end if
                end do
            end do
        end do
    contains
        logical function candidate(x, a, grp) result(ok)
            integer, value :: x, a, grp
            integer :: q, k, dx, da
            ok = .false.
            if (nodes(x)%kind /= N_NAME) return
            if (nodes(a)%kind /= N_NAME .and. nodes(a)%kind /= N_CALL) return
            if (ann(x)%rank /= 0 .or. ann(a)%rank /= 0) return
            if (ann(x)%ty /= ann(a)%ty .or. ann(x)%kind /= ann(a)%kind) return
            if (ann(x)%ty == TT_NONE .or. ann(x)%ty == TT_DERIVED .or. ann(x)%ty == TT_PROC) return
            if (nodes(a)%kind == N_CALL) then
                if (ann(a)%callee /= CALLEE_NONE) return
                do k = 1, nkids(a)
                    if (nodes(kid(a, k))%kind /= N_INT) return
                end do
            end if
            if (nodes(x)%name == nodes(u)%name .or. nodes(x)%name == nodes(a)%name) return
            if (is_alias(nodes(a)%name) .or. is_alias(nodes(x)%name)) return
            if (any([(alias_text(k)%s == nodes(x)%name, k=1, size(alias_text))])) return
            ! (Its declaration and the anchor's: the same type and length.)
            dx = decl_of(nodes(x)%name)
            da = decl_of(nodes(a)%name)
            if (ann(x)%ty == TT_CHAR) then
                if (dx == 0 .or. da == 0) return
                if (type_spec(nodes(dx)%op, nodes(dx)%a, nodes(dx)%c, 0, nodes(dx)%name) /= &
                    type_spec(nodes(da)%op, nodes(da)%a, nodes(da)%c, 0, nodes(da)%name)) return
            end if
            if (dx /= 0) then
                ! (SAVE: so must the anchor's storage be.)
                if (iand(nodes(dx)%ival, int(DECL_SAVE, kind=i8)) /= 0 .and. .not. in_common(nodes(a)%name)) then
                    if (da == 0) return
                    if (iand(nodes(da)%ival, int(DECL_SAVE, kind=i8)) == 0) return
                end if
            end if
            if (nodes(u)%a /= 0) then
                do k = 1, nkids(nodes(u)%a)
                    if (nodes(kid(nodes(u)%a, k))%name == nodes(x)%name) return
                end do
            end if
            if (in_common(nodes(x)%name)) return
            do q = 1, nkids(u)
                select case (nodes(kid(u, q))%kind)
                case (N_DATA, N_NAMELIST, N_ATTR)
                    if (named(kid(u, q), nodes(x)%name)) return
                case (N_EQUIV)
                    do k = 1, nkids(kid(u, q))
                        if (kid(kid(u, q), k) == grp) cycle
                        if (named(kid(kid(u, q), k), nodes(x)%name)) return
                    end do
                case (N_DECL)
                    if (kid(u, q) == dx) cycle
                    if (named(kid(u, q), nodes(x)%name)) return
                case default
                    if (stmt_fn_def(kid(u, q))) then
                        if (named(kid(u, q), nodes(x)%name)) return
                    end if
                end select
            end do
            ok = .true.
        end function candidate

        !> The declaration of name in u (0: none).
        integer function decl_of(name) result(d)
            character(*), intent(in) :: name
            integer :: q, k
            do q = 1, nkids(u)
                d = kid(u, q)
                if (nodes(d)%kind /= N_DECL) cycle
                do k = 1, nkids(d)
                    if (nodes(kid(d, k))%name == name) return
                end do
            end do
            d = 0
        end function decl_of

        logical function in_common(name) result(yes)
            character(*), intent(in) :: name
            integer :: q
            yes = .false.
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind == N_COMMON) then
                    if (named(kid(u, q), name)) yes = .true.
                end if
            end do
        end function in_common

        !> Whether name is that of node t or of a node under it.
        recursive logical function named(t, name) result(yes)
            integer, value :: t
            character(*), intent(in) :: name
            integer :: k
            yes = .false.
            if (t <= 0) return
            if (allocated(nodes(t)%name)) yes = nodes(t)%name == name
            if (.not. yes) yes = named(nodes(t)%a, name) .or. named(nodes(t)%b, name) .or. named(nodes(t)%c, name)
            do k = 1, nkids(t)
                if (yes) return
                yes = named(kid(t, k), name)
            end do
        end function named
    end subroutine find_aliases

    !> Which COMMON blocks to write as modules (cb_*, cm_of): those that the
    !> units written lay out alike wherever they appear (one unit may have
    !> only the first objects). A block stays COMMON where it is in a unit
    !> copied as written or a module, where a unit names an object of it in
    !> EQUIVALENCE or in DATA outside BLOCK DATA, or declares one of a
    !> derived type or with an attribute, an initial value, or bounds or a
    !> length not constant; and every block of a BLOCK DATA unit stays
    !> COMMON where one does. A library's blocks stay COMMON: written alone
    !> (no main program) its users, unseen, may declare them, and the
    !> program using it (--library-module) shares them with the library as
    !> COMMON, the library's module being written by the other run.
    subroutine plan_commons(root)
        integer, value :: root
        integer :: i
        logical :: changed
        if (allocated(cb_name)) deallocate (cb_name, cb_layout, cb_decls, cb_iso, cb_vars, cb_ok)
        allocate (cb_name(0), cb_layout(0), cb_decls(0), cb_iso(0), cb_vars(0), cb_ok(0))
        if (allocated(cm_of)) deallocate (cm_of)
        allocate (cm_of(size(nodes)))
        cm_of = 0
        if (allocated(ci_block)) deallocate (ci_block, ci_pos, ci_text)
        allocate (ci_block(0), ci_pos(0), ci_text(0))
        if (keep_common .or. .not. whole_program) return
        do i = 1, nkids(root)
            if (.not. pruned(kid(root, i))) call scan_unit(kid(root, i), kid(root, i), .false.)
        end do
        ! (A BLOCK DATA unit gives values to all of its blocks or to none
        ! of them: one block that stays COMMON keeps the others COMMON.)
        do
            changed = .false.
            do i = 1, nkids(root)
                if (is_block_data(kid(root, i))) call all_or_none(kid(root, i))
            end do
            if (.not. changed) exit
        end do
        do i = 1, nkids(root)
            if (.not. pruned(kid(root, i))) call scan_unit(kid(root, i), kid(root, i), .true.)
        end do
    contains
        !> Unit u (of top) and its internal procedures: each block's layout
        !> compared, or (mark) the groups and declarations of the blocks
        !> written as modules marked.
        recursive subroutine scan_unit(u, top, mark)
            integer, value :: u, top
            logical, value :: mark
            integer :: q, g, k, b, st, grp
            integer, allocatable :: objs(:)
            character(:), allocatable :: layout, decls, vars, iso
            do q = 1, nkids(u)
                st = kid(u, q)
                if (nodes(st)%kind == N_CONTAINS) then
                    do k = 1, nkids(st)
                        call scan_unit(kid(st, k), top, mark)
                    end do
                    cycle
                end if
                if (nodes(st)%kind /= N_COMMON) cycle
                do g = 1, nkids(st)
                    grp = kid(st, g)
                    b = block_index(nodes(grp)%name)
                    if (.not. cb_ok(b)) cycle
                    if (.not. mark .and. library_lines(top)) then
                        cb_ok(b) = .false.
                        cycle
                    end if
                    if (mark) then
                        cm_of(grp) = b
                        do k = 1, nkids(grp)
                            call mark_decls(u, nodes(kid(grp, k))%name)
                        end do
                        cycle
                    end if
                    ! (A block continued by another COMMON statement: all
                    ! its objects at the first.)
                    objs = block_objects(u, grp)
                    if (objs(1) /= kid(grp, 1)) cycle
                    if (.not. group_layout(u, top, grp, layout, decls, vars, iso)) then
                        cb_ok(b) = .false.
                    else if (len(cb_layout(b)%s) == 0) then
                        cb_layout(b)%s = layout
                        cb_decls(b)%s = decls
                        cb_vars(b)%s = vars
                        cb_iso(b)%s = iso
                    else if (len(layout) > len(cb_layout(b)%s)) then
                        ! (One unit's objects the first of another's, as
                        ! COMMON /C/ N where others have N, X, K: the
                        ! module has them all.)
                        if (layout(1:len(cb_layout(b)%s)) /= cb_layout(b)%s) then
                            cb_ok(b) = .false.
                        else
                            cb_layout(b)%s = layout
                            cb_decls(b)%s = cb_decls(b)%s//decls_after(decls, count_of(cb_vars(b)%s))
                            cb_vars(b)%s = cb_vars(b)%s//decls_after(vars, count_of(cb_vars(b)%s), '|')
                            call merge_iso(cb_iso(b)%s, iso)
                        end if
                    else if (cb_layout(b)%s(1:len(layout)) /= layout) then
                        cb_ok(b) = .false.
                    end if
                    if (cb_ok(b) .and. is_block_data(top)) then
                        if (.not. block_data_values(u, grp, b)) cb_ok(b) = .false.
                    end if
                end do
            end do
        end subroutine scan_unit

        !> The initial values the DATA statements of BLOCK DATA unit u give
        !> the objects of group grp (block b), recorded (ci_*): false unless
        !> every DATA statement of u gives whole variables their values as
        !> an initializer can (find_data_inits).
        logical function block_data_values(u, grp, b) result(ok)
            integer, value :: u, grp, b
            type(dinit_t), allocatable :: keep_dinits(:)
            integer, allocatable :: keep_dsets(:), objs(:)
            integer :: q, k, arm
            ok = .false.
            if (allocated(dinits)) call move_alloc(dinits, keep_dinits)
            if (allocated(dsets)) call move_alloc(dsets, keep_dsets)
            data_in_common = .true.
            call find_data_inits(u, .false.)
            data_in_common = .false.
            ok = .true.
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind /= N_DATA) cycle
                do k = 1, nkids(kid(u, q))
                    arm = kid(kid(u, q), k)
                    if (.not. any(dsets == arm)) ok = .false.
                end do
            end do
            if (ok) then
                objs = block_objects(u, grp)
                do k = 1, size(objs)
                    do q = 1, size(dinits)
                        if (dinits(q)%name /= nodes(objs(k))%name) cycle
                        if (any(ci_block == b .and. ci_pos == k)) then
                            ! (Given twice.)
                            ok = .false.
                            exit
                        end if
                        ci_block = [ci_block, b]
                        ci_pos = [ci_pos, k]
                        ci_text = [ci_text, str_t(dinits(q)%init)]
                        exit
                    end do
                end do
            end if
            deallocate (dinits, dsets)
            if (allocated(keep_dinits)) call move_alloc(keep_dinits, dinits)
            if (allocated(keep_dsets)) call move_alloc(keep_dsets, dsets)
        end function block_data_values

        !> BLOCK DATA unit u: if a block of it stays COMMON, every block of
        !> it does (changed set when that changes one).
        subroutine all_or_none(u)
            integer, value :: u
            integer :: q, g, b
            logical :: all_ok
            all_ok = .true.
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind /= N_COMMON) cycle
                do g = 1, nkids(kid(u, q))
                    b = block_index(nodes(kid(kid(u, q), g))%name)
                    if (.not. cb_ok(b)) all_ok = .false.
                end do
            end do
            if (all_ok) return
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind /= N_COMMON) cycle
                do g = 1, nkids(kid(u, q))
                    b = block_index(nodes(kid(kid(u, q), g))%name)
                    if (cb_ok(b)) then
                        cb_ok(b) = .false.
                        changed = .true.
                    end if
                end do
            end do
        end subroutine all_or_none

        !> The number of '|' in s.
        integer function count_of(s) result(n)
            character(*), intent(in) :: s
            integer :: i
            n = 0
            do i = 1, len(s)
                if (s(i:i) == '|') n = n + 1
            end do
        end function count_of

        !> The items of s after its first n (items ending each in sep, a new
        !> line by default).
        function decls_after(s, n, sep) result(r)
            character(*), intent(in) :: s
            integer, value :: n
            character, intent(in), optional :: sep
            character(:), allocatable :: r
            character :: c
            integer :: i, k
            c = achar(10)
            if (present(sep)) c = sep
            r = s
            do k = 1, n
                i = index(r, c)
                r = r(i + 1:)
            end do
        end function decls_after

        !> The ISO_FORTRAN_ENV names of more (|name|) added to iso.
        subroutine merge_iso(iso, more)
            character(:), allocatable, intent(inout) :: iso
            character(*), intent(in) :: more
            character(:), allocatable :: rest
            integer :: i
            rest = more(2:)
            do
                i = index(rest, '|')
                if (i == 0) exit
                if (index(iso, '|'//rest(1:i - 1)//'|') == 0) iso = iso//rest(1:i)
                rest = rest(i + 1:)
            end do
        end subroutine merge_iso

        !> The block named nm, added if new.
        integer function block_index(nm) result(b)
            character(*), intent(in) :: nm
            do b = 1, size(cb_name)
                if (cb_name(b)%s == nm) return
            end do
            cb_name = [cb_name, str_t(nm)]
            cb_layout = [cb_layout, str_t('')]
            cb_decls = [cb_decls, str_t('')]
            cb_vars = [cb_vars, str_t('')]
            cb_iso = [cb_iso, str_t('|')]
            cb_ok = [cb_ok, .true.]
            b = size(cb_name)
        end function block_index

        !> The layout of group grp of a COMMON statement of unit u (of top):
        !> each object's type and shape, ';' after each; the module's
        !> declarations of them; their names, '|' after each; the
        !> ISO_FORTRAN_ENV constants they need. False where the block must
        !> stay COMMON.
        logical function group_layout(u, top, grp, layout, decls, vars, iso) result(ok)
            integer, value :: u, top, grp
            character(:), allocatable, intent(out) :: layout, decls, vars, iso
            character(:), allocatable :: nm, ty, sh
            integer :: k, q, x, d, e
            integer, allocatable :: objs(:)
            integer(i8) :: ln
            logical :: found, okv
            ok = .false.
            layout = ''
            decls = ''
            vars = ''
            iso = '|'
            if (.not. unit_ok(u) .or. .not. unit_ok(top)) return
            if (nodes(top)%kind == N_MODULE) return
            ! (The block's objects in all the unit's COMMON statements.)
            objs = block_objects(u, grp)
            do k = 1, size(objs)
                x = objs(k)
                nm = nodes(x)%name
                if (x > size(ann)) return
                select case (ann(x)%ty)
                case (TT_INT, TT_REAL, TT_COMPLEX, TT_LOGICAL)
                    ty = module_type(ann(x)%ty, ann(x)%kind, iso)
                case (TT_CHAR)
                    if (ann(x)%kind /= 1) return
                    ty = ''
                case default
                    return
                end select
                sh = ''
                ln = 1
                found = .false.
                do q = 1, nkids(u)
                    select case (nodes(kid(u, q))%kind)
                    case (N_EQUIV)
                        if (names_under(kid(u, q), nm)) return
                    case (N_DATA)
                        ! (BLOCK DATA's: values the module's declarations
                        ! may take, block_data_values.)
                        if (.not. is_block_data(top) .and. names_under(kid(u, q), nm)) return
                    case (N_DECL)
                        d = kid(u, q)
                        do e = 1, nkids(d)
                            if (nodes(kid(d, e))%name /= nm) cycle
                            if (iand(nodes(d)%ival, not(int(DECL_SAVE, kind=i8))) /= 0) return
                            if (nodes(kid(d, e))%a /= 0) return
                            if (nodes(kid(d, e))%b /= 0) then
                                if (.not. const_shape(nodes(kid(d, e))%b, u, sh)) return
                            else if (nodes(d)%b /= 0) then
                                if (.not. const_shape(nodes(d)%b, u, sh)) return
                            end if
                            if (ann(x)%ty == TT_CHAR) then
                                ! (The length: the entity's own, or the
                                ! declaration's, or 1.)
                                found = .true.
                                if (nodes(d)%op /= BASE_CHARACTER .or. nodes(d)%a /= 0) return
                                if (nodes(kid(d, e))%d /= 0) then
                                    call unit_const_int(nodes(kid(d, e))%d, u, ln, okv)
                                    if (.not. okv) return
                                else if (nodes(d)%c /= 0) then
                                    call unit_const_int(nodes(d)%c, u, ln, okv)
                                    if (.not. okv) return
                                end if
                            end if
                        end do
                    end select
                end do
                if (ann(x)%ty == TT_CHAR) then
                    if (.not. found .or. ln < 0) return
                    ty = 'character(len='//int_str(ln)//')'
                end if
                layout = layout//ty//sh//';'
                decls = decls//ty//' :: '//nm//sh//achar(10)
                vars = vars//nm//'|'
            end do
            ok = .true.
        end function group_layout

        !> The declarations in unit u of name marked left out.
        subroutine mark_decls(u, nm)
            integer, value :: u
            character(*), intent(in) :: nm
            integer :: q, e
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind /= N_DECL) cycle
                do e = 1, nkids(kid(u, q))
                    if (nodes(kid(kid(u, q), e))%name == nm) cm_of(kid(kid(u, q), e)) = 1
                end do
            end do
        end subroutine mark_decls
    end subroutine plan_commons

    !> Whether u is a BLOCK DATA unit (which the parser makes a subroutine
    !> named "block data" and a number).
    logical function is_block_data(u)
        integer, value :: u
        is_block_data = .false.
        if (nodes(u)%kind /= N_FUNCTION) return
        if (.not. allocated(nodes(u)%name)) return
        is_block_data = index(nodes(u)%name, 'block data ') == 1
    end function is_block_data

    !> The shape sh (an explicit shape of unit u) with its bounds' values,
    !> as "(n, l:m)" (lower bounds of 1 left out); false where a bound is
    !> not a constant.
    logical function const_shape(sh, u, s) result(ok)
        integer, value :: sh, u
        character(:), allocatable, intent(out) :: s
        integer :: j, k
        integer(i8) :: lo, hi
        ok = .false.
        s = '('
        do j = 1, nkids(sh)
            k = kid(sh, j)
            lo = 1
            if (nodes(k)%kind == N_RANGE) then
                if (nodes(k)%ival == 1 .or. nodes(k)%b == 0) return
                if (nodes(k)%a /= 0) then
                    call unit_const_int(nodes(k)%a, u, lo, ok)
                    if (.not. ok) return
                end if
                call unit_const_int(nodes(k)%b, u, hi, ok)
            else
                call unit_const_int(k, u, hi, ok)
            end if
            if (.not. ok) return
            if (j > 1) s = s//', '
            if (lo /= 1) s = s//int_str(lo)//':'
            s = s//int_str(hi)
        end do
        s = s//')'
        ok = .true.
    end function const_shape

    !> Whether the tree under n names variable nm (or an element of it).
    recursive logical function names_under(n, nm) result(yes)
        integer, value :: n
        character(*), intent(in) :: nm
        integer :: j
        yes = .false.
        if (n <= 0) return
        if (nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL) then
            yes = nodes(n)%name == nm
            if (yes) return
        end if
        if (names_under(nodes(n)%a, nm) .or. names_under(nodes(n)%b, nm) .or. names_under(nodes(n)%c, nm) .or. &
            names_under(nodes(n)%d, nm)) then
            yes = .true.
            return
        end if
        do j = 1, nkids(n)
            if (names_under(kid(n, j), nm)) then
                yes = .true.
                return
            end if
        end do
    end function names_under

    !> Intrinsic type ty of kind k as a module of COMMON objects declares
    !> it: a kind not the default by its ISO_FORTRAN_ENV constant, added to
    !> iso (|name|), where there is one.
    function module_type(ty, k, iso) result(s)
        integer, value :: ty, k
        character(:), allocatable, intent(inout) :: iso
        character(:), allocatable :: s, nm
        select case (ty)
        case (TT_INT); s = 'integer'
        case (TT_REAL); s = 'real'
        case (TT_COMPLEX); s = 'complex'
        case default; s = 'logical'
        end select
        if (k == 4) return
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
        if (nm == 'real64' .and. dp_kinds) then
            s = s//'(kind=dp)'
            if (index(iso, '|sfort_kinds:dp|') == 0) iso = iso//'sfort_kinds:dp|'
            return
        end if
        if (len(nm) == 0) then
            s = s//'(kind='//int_str(int(k, kind=i8))//')'
        else
            s = s//'(kind='//nm//')'
            if (index(iso, '|'//nm//'|') == 0) iso = iso//nm//'|'
        end if
    end function module_type

    !> BLOCK DATA unit u: left out where its blocks are modules (their
    !> declarations have its values), else copied as written.
    subroutine emit_block_data(u)
        integer, value :: u
        integer :: q, g, grp
        character(:), allocatable :: mods, what
        mods = ''
        what = trim(adjustl(source_line(nodes(u)%line)))
        do q = 1, nkids(u)
            if (nodes(kid(u, q))%kind /= N_COMMON) cycle
            do g = 1, nkids(kid(u, q))
                grp = kid(kid(u, q), g)
                if (grp <= size(cm_of)) then
                    if (cm_of(grp) > 0) then
                        if (len(mods) > 0) mods = mods//', '
                        mods = mods//common_module(cm_of(grp))
                        cycle
                    end if
                end if
                call copy_unit(u, what, 'its COMMON blocks are not written as modules')
                return
            end do
        end do
        call comments_before(nodes(u)%line)
        cmt_last = max(cmt_last, nodes(u)%end_line)
        call put_comment('! sfort: '//what//': its values initialize '//mods)
        report = report//'translated '//what//' (into '//mods//')'//achar(10)
    end subroutine emit_block_data

    !> The modules of the COMMON blocks plan_commons chose.
    subroutine emit_common_modules()
        integer :: b, i, j, k
        character(:), allocatable :: rest, names
        do b = 1, size(cb_name)
            if (.not. cb_ok(b) .or. len(cb_layout(b)%s) == 0) cycle
            call put_blank()
            call put('module '//common_module(b))
            call note_gen_module(common_module(b), 0, .false.)
            depth = depth + 1
            k = 0
            if (index(cb_iso(b)%s, '|sfort_kinds:dp|') > 0) then
                call put('use sfort_kinds, only: dp')
                kinds_used = .true.
                i = index(cb_iso(b)%s, '|sfort_kinds:dp|')
                cb_iso(b)%s = cb_iso(b)%s(1:i)//cb_iso(b)%s(i + 16:)
                k = 1
            end if
            if (len(cb_iso(b)%s) > 1) then
                names = cb_iso(b)%s(2:len(cb_iso(b)%s) - 1)
                do i = 1, len(names)
                    if (names(i:i) == '|') names = names(1:i - 1)//', '//names(i + 1:)
                end do
                call put('use, intrinsic :: iso_fortran_env, only: '//names)
            end if
            call put(inone(0))
            if (k == 1) call put('private :: dp')
            rest = cb_decls(b)%s
            k = 0
            do
                i = index(rest, achar(10))
                if (i == 0) exit
                k = k + 1
                ! (With the value BLOCK DATA gives it.)
                j = findloc(ci_block == b .and. ci_pos == k, .true., dim=1)
                if (j > 0) then
                    call put(rest(1:i - 1)//' = '//ci_text(j)%s)
                else
                    call put(rest(1:i - 1))
                end if
                rest = rest(i + 1:)
            end do
            depth = depth - 1
            call put('end module '//common_module(b))
        end do
    end subroutine emit_common_modules

    !> The module of COMMON block b: common_NAME, or blank_common.
    function common_module(b) result(s)
        integer, value :: b
        character(:), allocatable :: s
        if (len(cb_name(b)%s) == 0) then
            s = 'blank_common'
        else
            s = 'common_'//cb_name(b)%s
        end if
    end function common_module

    !> The objects of the COMMON block of group grp (of a COMMON statement
    !> of unit u) in u, in order: a block may be continued by another COMMON
    !> statement of the unit.
    function block_objects(u, grp) result(objs)
        integer, value :: u, grp
        integer, allocatable :: objs(:)
        integer :: q, g, k
        allocate (objs(0))
        do q = 1, nkids(u)
            if (nodes(kid(u, q))%kind /= N_COMMON) cycle
            do g = 1, nkids(kid(u, q))
                if (nodes(kid(kid(u, q), g))%name /= nodes(grp)%name) cycle
                objs = [objs, (kid(kid(kid(u, q), g), k), k=1, nkids(kid(kid(u, q), g)))]
            end do
        end do
    end function block_objects

    !> The USE of the module of each COMMON block of unit u written as one,
    !> its objects renamed to u's names.
    subroutine emit_common_uses(u)
        integer, value :: u
        integer :: q, g, grp, k, b, i
        integer, allocatable :: objs(:)
        character(:), allocatable :: s, rest, mv
        if (.not. allocated(cm_of)) return
        do q = 1, nkids(u)
            if (nodes(kid(u, q))%kind /= N_COMMON) cycle
            do g = 1, nkids(kid(u, q))
                grp = kid(kid(u, q), g)
                if (grp > size(cm_of)) cycle
                b = cm_of(grp)
                if (b == 0) cycle
                ! (One USE for the block's objects in all its COMMON
                ! statements, written at the first.)
                objs = block_objects(u, grp)
                if (objs(1) /= kid(grp, 1)) cycle
                s = 'use '//common_module(b)//', only: '
                rest = cb_vars(b)%s
                do k = 1, size(objs)
                    i = index(rest, '|')
                    mv = rest(1:i - 1)
                    rest = rest(i + 1:)
                    if (k > 1) s = s//', '
                    if (nodes(objs(k))%name == mv) then
                        s = s//mv
                    else
                        s = s//nodes(objs(k))%name//' => '//mv
                    end if
                end do
                call put(s)
            end do
        end do
    end subroutine emit_common_uses

    !> The INTENT the typing finds entity j of declaration st (of the unit
    !> being written) can have, where it is a dummy argument declared
    !> without one: see inferred_intent.
    integer function in_dummy(st, j) result(k)
        integer, value :: st, j
        k = 0
        if (iand(nodes(st)%ival, int(DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT, kind=i8)) /= 0) return
        k = inferred_intent(nodes(kid(st, j))%name)
    end function in_dummy

    !> The INTENT the typing finds dummy nm of the unit being written can
    !> have: 1 IN (dummy_in), 2 OUT (dummy_out), 3 INOUT (dummy_inout), 0
    !> none (or not a dummy).
    integer function inferred_intent(nm) result(k)
        character(*), intent(in) :: nm
        k = 0
        if (.not. dummy_of(nm)) return
        k = intent_for(cur_u, nm)
    end function inferred_intent

    !> The INTENT the backend gives dummy nm of procedure u, which has none
    !> (1 IN, 2 OUT, 3 INOUT, 0 none), at intent_level.
    integer function intent_for(u, nm) result(k)
        integer, value :: u
        character(*), intent(in) :: nm
        k = 0
        if (intent_level == 0) return
        k = callback_intent(u, nm)
        if (k > 0) return
        if (dummy_in(u, nm)) then
            k = 1
        else if (has_pdums(u) .and. .not. dummy_procedure(u, nm) .and. .not. stmts_define(u, nm)) then
            ! (Passed only where an abstract interface says INTENT(IN).)
            k = 1
        else if (dummy_out(u, nm)) then
            k = 2
        else if (dummy_inout(u, nm)) then
            k = 3
        else if ((intent_level == 2 .and. whole_program) .or. intent_level == 3) then
            ! (At 2 not in a library: its users' calls, unseen, may pass a
            ! constant. At 3 in a library too, whose users' calls pass a
            ! copy of a constant: copy_arg.)
            if (dummy_maybe_inout(u, nm)) k = 3
        end if
    end function intent_for

    !> The interface assumed for dummy procedure number j of p
    !> (assumed_iface); for one p only passes on, never calls (at
    !> --procedure-interfaces=functions), that of the dummies it is passed
    !> to, where they agree.
    recursive subroutine chain_assumed(p, j, key, text, depth)
        integer, value :: p, j, depth
        character(:), allocatable, intent(out) :: key, text
        character(:), allocatable :: k1, t1, k2, t2
        integer, allocatable :: calls(:)
        integer :: e, as_fn
        call assumed_iface(p, j, key, text)
        if (len(key) > 0 .or. depth > 8 .or. proc_iface_level /= 3) return
        if (.not. dummy_calls(p, nodes(kid(nodes(p)%a, j))%name, calls, as_fn, .true.)) return
        if (size(calls) > 0) return
        k1 = ''
        t1 = ''
        do e = 1, npe
            if (pe_kind(e) /= 2 .or. pe_q(e) /= p .or. pe_qj(e) /= j) cycle
            call chain_assumed(pe_p(e), pe_j(e), k2, t2, depth + 1)
            if (len(k2) == 0 .or. (len(k1) > 0 .and. k2 /= k1)) return
            k1 = k2
            t1 = t2
        end do
        key = k1
        text = t1
    end subroutine chain_assumed

    !> The INTENT dummy nm of procedure u takes from a library's interface
    !> (cb_intents), or 0.
    integer function callback_intent(u, nm) result(k)
        integer, value :: u
        character(*), intent(in) :: nm
        integer :: q
        k = 0
        if (.not. allocated(cb_intents) .or. u <= 0) return
        if (u > size(cb_intents)) return
        if (.not. allocated(cb_intents(u)%s)) return
        if (nodes(u)%a <= 0) return
        do q = 1, min(nkids(nodes(u)%a), len(cb_intents(u)%s))
            if (nodes(kid(nodes(u)%a, q))%name == nm) k = iachar(cb_intents(u)%s(q:q)) - iachar('0')
        end do
    end function callback_intent

    !> The procedures of the program passed to a dummy procedure of a
    !> library's procedure (--library-module) for which the library,
    !> written alone at --procedure-interfaces=functions, assumed an
    !> interface from how it calls the dummy (no call of the library itself
    !> passing it anything): they take that interface's INTENTs
    !> (cb_intents), which must match. One passed to dummies with different
    !> ones keeps the first.
    subroutine plan_lib_callbacks()
        integer :: e, f, q, p, j, i, c
        character(:), allocatable :: key, text, its
        logical :: inside, saved_kinds
        if (.not. allocated(cb_intents)) allocate (cb_intents(size(nodes)))
        if (proc_iface_level /= 3 .or. .not. allocated(lib_modules)) return
        if (size(lib_modules) == 0) return
        do e = 1, npe
            if (pe_kind(e) /= 1) cycle
            p = pe_p(e)
            j = pe_j(e)
            q = pe_q(e)
            if (lib_unit(p) == 0 .or. lib_unit(q) > 0) cycle
            if (allocated(cb_intents(q)%s)) cycle
            ! (Not one the library itself passes something.)
            inside = .false.
            do f = 1, npe
                if (pe_p(f) == p .and. pe_j(f) == j .and. library_lines(pe_e(f))) inside = .true.
            end do
            if (inside) cycle
            saved_kinds = kinds_used
            call chain_assumed(p, j, key, text, 0)
            kinds_used = saved_kinds
            if (len(key) == 0) cycle
            ! (The digit ending each argument's part of the key.)
            its = ''
            i = index(key, '|')
            if (i == 0) cycle
            do
                c = index(key(i + 1:), '|')
                if (c == 0) then
                    c = index(key(i + 1:), '=')
                    its = its//key(i + c - 1:i + c - 1)
                    exit
                end if
                its = its//key(i + c - 1:i + c - 1)
                i = i + c
            end do
            if (index(key(1:3), 'F') > 0) its = repeat('1', len(its))
            cb_intents(q)%s = its
            ! (Assumed-shape dummies of the interface, '(:' in their part of
            ! the key: --callback-shape=assumed.)
            if (index(key, '(:') > 0) then
                if (.not. allocated(cb_shapes)) allocate (cb_shapes(size(nodes)))
                cb_shapes(q)%s = ''
                i = index(key, '|')
                do
                    c = index(key(i + 1:), '|')
                    if (c == 0) c = index(key(i + 1:), '=')
                    if (c == 0) exit
                    cb_shapes(q)%s = cb_shapes(q)%s//merge('a', ' ', index(key(i + 1:i + c - 1), '(:') > 0)
                    if (key(i + c:i + c) == '=') exit
                    i = i + c
                end do
            end if
        end do
    end subroutine plan_lib_callbacks

    !> Whether nm is a dummy argument of the unit being written.
    logical function dummy_of(nm) result(yes)
        character(*), intent(in) :: nm
        integer :: q, args
        yes = .false.
        if (cur_u <= 0) return
        if (nodes(cur_u)%kind /= N_FUNCTION) return
        args = nodes(cur_u)%a
        if (args <= 0) return
        do q = 1, nkids(args)
            if (nodes(kid(args, q))%kind /= N_NAME) cycle
            if (nodes(kid(args, q))%name == nm) yes = .true.
        end do
    end function dummy_of

    !> Whether entity e of a declaration declares an object of a COMMON
    !> block written as a module.
    logical function common_decl(e) result(yes)
        integer, value :: e
        yes = .false.
        if (allocated(cm_of)) then
            if (e <= size(cm_of)) yes = cm_of(e) == 1
        end if
    end function common_decl

    !> Whether nm is an object of a COMMON block of unit u written as a
    !> module (declared there, not in u).
    logical function common_object(u, nm) result(yes)
        integer, value :: u
        character(*), intent(in) :: nm
        integer :: q, g, grp, k
        yes = .false.
        if (.not. allocated(cm_of)) return
        do q = 1, nkids(u)
            if (nodes(kid(u, q))%kind /= N_COMMON) cycle
            do g = 1, nkids(kid(u, q))
                grp = kid(kid(u, q), g)
                if (grp > size(cm_of)) cycle
                if (cm_of(grp) == 0) cycle
                do k = 1, nkids(grp)
                    if (nodes(kid(grp, k))%name == nm) yes = .true.
                end do
            end do
        end do
    end function common_object

    !> Whether name is an alias written as an associate name (find_aliases).
    logical function is_alias(name) result(yes)
        character(*), intent(in) :: name
        integer :: k
        yes = .false.
        if (.not. allocated(alias_name)) return
        do k = 1, size(alias_name)
            if (alias_name(k)%s == name) yes = .true.
        end do
    end function is_alias

    !> The unit's aliases as associate names, around its executable part.
    subroutine open_aliases()
        character(:), allocatable :: s
        integer :: k
        s = ''
        do k = 1, size(alias_name)
            if (k > 1) s = s//', '
            s = s//alias_name(k)%s//' => '//alias_text(k)%s
        end do
        call put('associate ('//s//')')
        depth = depth + 1
        aliases_open = .true.
    end subroutine open_aliases

    subroutine close_aliases()
        if (.not. aliases_open) then
            if (allocated(alias_name)) deallocate (alias_name, alias_text, alias_group)
            return
        end if
        depth = depth - 1
        call put('end associate')
        aliases_open = .false.
        deallocate (alias_name, alias_text, alias_group)
    end subroutine close_aliases

    !> Whether statement st defines a statement function, F(X) = ...
    logical function stmt_fn_def(st) result(yes)
        integer, value :: st
        yes = .false.
        if (nodes(st)%kind /= N_ASSIGN) return
        if (nodes(st)%a <= 0) return
        if (nodes(nodes(st)%a)%kind /= N_CALL) return
        yes = ann(nodes(st)%a)%callee == CALLEE_STMT_FN
    end function stmt_fn_def

    !> A name in the executable part: a VALUE array's copy for the dummy.
    function renamed(nm) result(s)
        character(*), intent(in) :: nm
        character(:), allocatable :: s
        integer :: i
        s = nm
        do i = 1, nsub
            if (sub_names(i)%s == nm) then
                s = int_str(sub_vals(i))
                if (sub_vals(i) < 0) s = '('//s//')'
                return
            end if
        end do
        if (no_rename) return
        do i = nval, 1, -1
            if (.not. val_active(i)) cycle
            if (nodes(val_ent(i))%name == nm) then
                s = 'sfort_'//nm
                return
            end if
        end do
    end function renamed

    ! ------------------------------------------------------------------ constructors
    logical function has_moves(c) result(yes)
        integer, value :: c
        integer :: j
        yes = .false.
        if (nodes(c)%kind /= N_CALL) return
        do j = 1, nkids(c)
            if (moved(kid(c, j))) yes = .true.
        end do
    end function has_moves

    !> x = t(..., m, ...): the constructor without the moved arguments (by
    !> keyword), then each moved one assigned if allocated.
    subroutine emit_moves(st, lb)
        integer, value :: st
        character(*), intent(in) :: lb
        integer :: c, j, k
        character(:), allocatable :: s, target, comp
        c = nodes(st)%b
        target = expr_text(nodes(st)%a)
        s = ''
        do j = 1, nkids(c)
            k = kid(c, j)
            if (moved(k)) cycle
            if (len(s) > 0) s = s//', '
            if (nodes(k)%kind == N_KWARG) then
                s = s//expr_text(k)
            else
                s = s//kwname(k)%s//'='//expr_text(k)
            end if
        end do
        call put(lb//target//' = '//nodes(c)%name//'('//s//')')
        do j = 1, nkids(c)
            k = kid(c, j)
            if (.not. moved(k)) cycle
            if (nodes(k)%kind == N_KWARG) then
                comp = nodes(k)%name
                call put('if (allocated('//expr_text(nodes(k)%a)//')) '//target//'%'//comp//' = '// &
                         expr_text(nodes(k)%a))
            else
                comp = kwname(k)%s
                call put('if (allocated('//expr_text(k)//')) '//target//'%'//comp//' = '//expr_text(k))
            end if
        end do
    end subroutine emit_moves

    ! ------------------------------------------------------------------ --dump-types
    !> Each typed expression, by line and column (for developing sfort).
    subroutine dump_types(unit)
        integer, value :: unit
        integer :: n
        do n = 1, size(ann)
            if (n > size(nodes)) exit
            if (ann(n)%ty == TT_NONE) cycle
            if (nodes(n)%kind >= N_PROGRAM .or. nodes(n)%kind == N_KWARG) cycle
            write (unit, '(i0,a,i0,a)') nodes(n)%line, ':', nodes(n)%col, ': '//expr_text(n)//' :: '// &
                type_name_of(ann(n))
        end do
    end subroutine dump_types

end module sf_emit_fortran
