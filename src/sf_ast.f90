! SPDX-License-Identifier: MIT
!> Syntax tree: one node array; nodes refer to children by index.
module sf_ast
    use sf_base, only: i8, dp
    implicit none
    private
    public :: node_t, nodes, new_node, add_kid, nkids, kid
    public :: set_a, set_b, set_c, set_d, set_modes, set_name, set_kid, drop_kid
    public :: zarg_t, zargs, nzargs, add_zarg, find_zarg
    public :: do_ends, ndo_ends, unused_formats, nunused_formats, note_do_end, note_unused_format

    !> Expression node kinds
    integer, parameter, public :: N_INT = 1, N_REAL = 2, N_LOGIC = 3, N_STR = 4, N_NAME = 5, &
                                  N_UNARY = 6, N_BINARY = 7, N_CALL = 8, N_KWARG = 9, &
                                  N_RANGE = 10, N_ARRAY_CONS = 11, N_IMPLIED_DO = 12, N_SHAPE = 13, &
                                  N_SUBSTR = 14, N_COMPONENT = 15, N_BOZ = 16, N_COND = 17, &
                                  N_MULTI = 18, N_COINDEX = 19
    !> Statement node kinds
    integer, parameter, public :: N_PROGRAM = 20, N_IMPLICIT_NONE = 21, N_DECL = 22, N_ENTITY = 23, &
                                  N_ASSIGN = 24, N_IF = 25, N_ARM = 26, N_DO = 27, N_DO_WHILE = 28, &
                                  N_DO_FOREVER = 29, N_EXIT = 30, N_CYCLE = 31, N_PRINT = 32, &
                                  N_STOP = 33, N_CONTINUE = 34, N_CALL_STMT = 35, N_ALLOCATE = 36, &
                                  N_DEALLOCATE = 37, N_RETURN = 38, N_USE = 39, N_ACCESS = 40, &
                                  N_SELECT = 41, N_CASE = 42, N_READ = 43, N_TYPEDEF = 44, N_WHERE = 45, N_IOCTL = 46, N_CPLX = 47, N_CONTAINS = 48, N_BINDING = 49, N_ATTR = 50, N_DATA = 51, N_DATA_SET = 52, N_INTERFACE = 53, N_GOTO = 54, N_ARITH_IF = 55, &
                                  N_BLOCK = 56, N_ASSOCIATE = 57, N_PTR_ASSIGN = 58, N_NULLIFY = 59, &
                                  N_SELECT_TYPE = 60, N_TYPE_GUARD = 61, N_FORALL = 62, N_FORALL_SPEC = 63, &
                                  N_FORALL_PUSH = 64, N_ENUM_TYPE = 65, &
                                  N_DO_CONCURRENT = 66, N_LOCALITY = 67, N_SELECT_RANK = 68, &
                                  N_NAMELIST = 69, N_SYNC = 70, N_LOCK = 71, N_EVENT = 72, &
                                  N_EQUIV = 73, N_COMMON = 74
    !> Program units
    integer, parameter, public :: N_FILE = 75, N_MODULE = 76, N_FUNCTION = 77, N_ARGLIST = 78
    !> Operators (node%op for N_UNARY and N_BINARY)
    integer, parameter, public :: OP_ADD = 1, OP_SUB = 2, OP_MUL = 3, OP_DIV = 4, OP_POW = 5, &
                                  OP_EQ = 6, OP_NE = 7, OP_LT = 8, OP_LE = 9, OP_GT = 10, OP_GE = 11, &
                                  OP_AND = 12, OP_OR = 13, OP_EQV = 14, OP_NEQV = 15, OP_NOT = 16, &
                                  OP_NEG = 17, OP_PLUS = 18, OP_CONCAT = 19, &
                                  OP_DEFINED = 20
    !> Locality of a variable in DO CONCURRENT (N_LOCALITY kids' ival), and the
    !> REDUCE operations that are intrinsic functions (their op).
    integer, parameter, public :: LOC_LOCAL = 1, LOC_LOCAL_INIT = 2, LOC_SHARED = 3, LOC_REDUCE = 4
    integer, parameter, public :: RED_MAX = 101, RED_MIN = 102, RED_IAND = 103, RED_IOR = 104, RED_IEOR = 105
    !> Declared base types (N_DECL op)
    integer, parameter, public :: BASE_INTEGER = 1, BASE_REAL = 2, BASE_LOGICAL = 3, BASE_DOUBLE = 4, &
                                  BASE_CHARACTER = 5, BASE_DERIVED = 6, BASE_COMPLEX = 7, BASE_DCOMPLEX = 8, &
                                  BASE_IMPLICIT = 9, BASE_PROCEDURE = 10, BASE_TYPEOF = 11
    !> `BASE_TYPEOF`: TYPEOF(x) or CLASSOF(x) (F2023, DECL_CLASS), name = x. The
    !> parser gives it x's type when x is declared in the unit or a host
    !> (resolve_typeofs); the compiler, from x's symbol otherwise.
    !> N_CALL ival of a call the compiler made of an intrinsic function itself
    !> (z%re as REAL(z)): a generic of the same name does not take it.
    integer, parameter, public :: INTRINSIC_CALL = -7
    !> Declaration attribute bits (N_DECL ival)
    integer, parameter, public :: DECL_PARAMETER = 1, DECL_ALLOCATABLE = 2, DECL_INTENT_IN = 4, &
                                  DECL_INTENT_OUT = 8, DECL_INTENT_INOUT = 16, DECL_PRIVATE = 32, &
                                  DECL_PUBLIC = 64, DECL_OPTIONAL = 128, DECL_LEN_STAR = 256, &
                                  DECL_LEN_COLON = 512, DECL_PROTECTED = 1024, DECL_SAVE = 2048, &
                                  DECL_CLASS = 4096, DECL_EXTERNAL = 8192, DECL_POINTER = 16384, &
                                  DECL_TARGET = 32768, DECL_NOPASS = 65536, DECL_PASS = 131072, &
                                  DECL_VALUE = 262144, DECL_VOLATILE = 524288, DECL_CONTIGUOUS = 1048576, &
                                  DECL_KIND = 2097152, DECL_LEN = 4194304, DECL_BIND = 8388608
    !> Function prefix bits (N_FUNCTION ival)
    integer, parameter, public :: FN_PURE = 1, FN_ELEMENTAL = 2, FN_RECURSIVE = 4, FN_IMPURE = 8
    !> A separate module procedure (F2008): an interface body or definition
    !> with the MODULE prefix; MODULE PROCEDURE name ... END PROCEDURE, whose
    !> interface is that of its interface body; a procedure merged into its
    !> module from a submodule (see merge_submodules in sf_parser).
    integer, parameter, public :: FN_MODULE = 16, FN_MODPROC = 32, FN_FROMSUB = 64
    !> SIMPLE (F2023): also FN_PURE.
    integer, parameter, public :: FN_SIMPLE = 128
    !> BIND(C) (and BIND(C, NAME=...)) on a procedure; on a derived type, its
    !> N_TYPEDEF has d = 1.
    integer, parameter, public :: FN_BIND = 256
    !> A separate module procedure once merge_submodules has given it its
    !> interface body's interface (and cleared FN_MODULE and FN_MODPROC).
    integer, parameter, public :: FN_SEPARATE = 512
    !> A procedure with a SAVE statement naming nothing: all its locals are
    !> SAVE (the parser marks their declarations; this tells the compiler
    !> about the ones typed implicitly, for -finit-...).
    integer, parameter, public :: FN_SAVE_ALL = 1024
    !> N_IMPLICIT_NONE ival bits: IMPLICIT NONE (TYPE), IMPLICIT NONE (EXTERNAL).
    integer, parameter, public :: IMPLICIT_NONE_TYPE = 1, IMPLICIT_NONE_EXTERNAL = 2
    !> IMPLICIT type (letters), ... (F77): an N_IMPLICIT_NONE with ival =
    !> IMPLICIT_MAP and a kid for each range of letters: an N_NAME with name =
    !> its first and last letters ("ah"), op = the base type, a = its kind
    !> (an expression) or 0.
    integer, parameter, public :: IMPLICIT_MAP = 4

    !> Field use by kind:
    !>   N_SELECT_TYPE: name = construct name, a = selector, c = N_NAME of the
    !>           associate name or 0; kids = N_TYPE_GUARD (op = 1 TYPE IS, 2 CLASS
    !>           IS, 3 CLASS DEFAULT; name = the type; kids = statements).
    !>   N_ALLOCATE name = the type of ALLOCATE (t :: x), or ''.
    !>   N_INTERFACE op = 1 for an ABSTRACT INTERFACE.
    !>   N_PTR_ASSIGN: a => b (a = the pointer, b = the target or null()).
    !>   N_NULLIFY: kids = pointers.
    !>   N_ENUM_TYPE: ENUMERATION TYPE name (F2023); kids = N_ENTITY enumerators
    !>           in order; ival = 1 PRIVATE, 2 PUBLIC; branches = its number once
    !>           compiled (so that compiling it again gives the same type).
    !>   An N_ENTITY's initializer "=> null()" is in a, with ival = 1; an
    !>   enumerator of ENUM, BIND(C) has ival = 2 (its value in a).
    !>   N_BLOCK: name = construct name, kids = specification statements, then
    !>           executable ones.
    !>   N_ASSOCIATE: name = construct name, a = N_ARGLIST of N_KWARG (name =
    !>           associate name, a = selector), kids = statements.
    !>   N_GOTO: GO TO ival; or computed GO TO (op = 1): kids = N_INT labels
    !>           (ival = label), a = the INTEGER expression choosing one.
    !>   N_ARITH_IF: IF (a) l1, l2, l3: kids = three N_INT labels.
    !>   A label on END DO, END IF, END SELECT or END becomes a labeled
    !>   N_CONTINUE at the end of the DO body, after the construct, or at the
    !>   end of the unit.
    !>   N_INTERFACE: an interface block; name = the generic name ('' for none,
    !>           'operator(+)', 'operator(.dot.)', 'assignment(=)' for those);
    !>           kids = N_FUNCTION interface bodies and N_NAME specific procedures.
    !>   N_BINARY or N_UNARY with op = OP_DEFINED: a defined operator, name = '.dot.'.
    !>   N_FILE kids may also be N_FUNCTION: external procedures.
    !>   N_NAMELIST: kids = N_ARGLIST groups (name = the group's name, kids =
    !>           N_NAME objects). In READ and WRITE, NML=g is the format: an
    !>           N_NAME with ival = 1.
    !>   N_DATA: kids = N_DATA_SET (a = N_ARGLIST of objects, b = N_ARGLIST of
    !>           values, each an expression or an N_KWARG with a = repeat count and
    !>           b = value).
    !>   N_ATTR: an attribute statement (name = DIMENSION, PARAMETER, SAVE, ...;
    !>           ival = DECL_ bits for INTENT), kids = N_ENTITY. The parser merges
    !>           them into the declarations (see normalize_spec), so the compiler
    !>           never sees one. BASE_IMPLICIT in an N_DECL: no type was declared.
    !>   N_BINDING: a type-bound procedure: name = binding, a = N_NAME of the
    !>           procedure (0 for the binding's name), b = N_NAME of the PASS
    !>           argument or 0, ival = 1 for NOPASS.
    !>   N_TYPEDEF kids: N_DECL components, then N_BINDING bindings; a = N_NAME
    !>           of the parent type (EXTENDS) or 0; op = 1 for ABSTRACT; b =
    !>           N_ARGLIST of N_NAME type parameters (a parameterized derived
    !>           type), declared among the kids by N_DECL with DECL_KIND or
    !>           DECL_LEN, or 0.
    !>   N_DECL of TYPE(t(...)) or CLASS(t(...)): d = N_ARGLIST of the type
    !>           parameter values (expressions or N_KWARG; an N_RANGE for "*"
    !>           (ival = 1) or ":" (ival = 0)), or 0.
    !>   N_BINDING ival = 2 for DEFERRED, c = N_NAME of its interface; ival = 4
    !>           for GENERIC (name = the generic, kids = N_NAME bindings); ival = 8
    !>           for FINAL (kids = N_NAME subroutines).
    !>   N_CALL_STMT: a = N_COMPONENT designator for CALL obj%binding(...), else 0.
    !>   N_CONTAINS: the internal procedures (N_FUNCTION kids) of a program or
    !>           procedure; it is the last kid of its host.
    !>   N_CPLX: a COMPLEX literal (a, b): a = real part, b = imaginary part.
    !>   N_BOZ: a BOZ literal constant; name = its letter (b, o or z) and digits, as in "zff".
    !>   N_INT/N_REAL: name = literal text.  N_LOGIC: ival = 0/1, name = its kind ("" for none).  N_STR: name = value, b = its kind (N_INT or N_NAME of kind_'text') or 0.
    !>   N_NAME: name.  N_UNARY: op, a.  N_BINARY: op, a, b.  N_CALL: name, kids = arguments
    !>     (d = N_ARGLIST of the type parameters of a structure constructor
    !>     t(...)(...) of a parameterized derived type, else 0).
    !>   N_KWARG: name = keyword, a = value.
    !>   N_RANGE: subscript triplet or bound spec lo:hi:stride; a, b, c = 0 when absent;
    !>            ival = 1 for an implied bound "*" in place of hi.
    !>   N_ARRAY_CONS: op = type-spec base type (0 = none), a = kind expression,
    !>           b = CHARACTER length expression or 0, kids = items.
    !>   N_IMPLIED_DO: a = N_NAME variable, b = start, c = end, d = step (0 = 1), kids = items.
    !>   N_SHAPE: kids = bound specs (an expression for hi, or N_RANGE).
    !>   N_SUBSTR: a = designator (an array element), b = N_RANGE of the substring.
    !>   N_COMPONENT: a%name(kids): a = the parent designator, name = component,
    !>           kids = subscripts of the component (none for a whole component),
    !>           c = the equivalent reference to a flattened variable (set by the compiler).
    !>   N_TYPEDEF: name, ival = 1 PRIVATE / 2 PUBLIC / 0, kids = N_DECL components;
    !>   c = 1 when a PRIVATE statement makes the components PRIVATE by default.
    !>   N_ALLOCATE / N_DEALLOCATE: kids = objects and N_KWARG options such as STAT=.
    !>   N_ACCESS: PRIVATE (ival = 1) or PUBLIC (ival = 0) statement; kids = N_NAME
    !>           entities, none for the module's default.
    !>   N_SELECT: name = construct name, a = selector expression, kids = N_CASE.
    !>   N_MULTI: a multiple subscript (F2023), @v (a = v) or @lo:hi:st (a = an
    !>   N_RANGE of rank-1 arrays), standing for size(v) subscripts.
    !>   N_COINDEX: a coindexed object x[i, j] (coarrays): a = the designator
    !>           (x, a(2)), kids = cosubscripts and N_KWARG (STAT=, TEAM=, ...).
    !>   N_ENTITY: c = its coshape (an N_SHAPE of N_RANGE, as for a shape;
    !>           ival 1 on the last for "*") for a coarray, or 0.
    !>   N_SYNC: SYNC ALL (op 1), SYNC IMAGES (op 2; a = the image set, or 0
    !>           with ival = 1 for "*"), SYNC MEMORY (op 3); kids = N_KWARG
    !>           STAT= and ERRMSG=. N_LOCK: LOCK (op 1) or UNLOCK (op 2) of a;
    !>           N_EVENT: EVENT POST (op 1) or EVENT WAIT (op 2) of a; kids =
    !>           their N_KWARG specifiers. CRITICAL is an N_BLOCK with ival = 2
    !>           (a = N_ARGLIST of its STAT= and ERRMSG=, or 0).
    !>   N_COND: a conditional expression (F2023), (c1 ? e1 : c2 ? e2 : e):
    !>           kids = c1, e1, c2, e2, ..., e (an odd number). As an actual
    !>           argument a consequent may be N_NAME "$nil" (.NIL.: absent).
    !>   N_SELECT_RANK: name = construct name, a = selector (an assumed-rank
    !>           array), c = N_NAME of the associate name or 0, kids = N_CASE
    !>           (ival = 1 for RANK DEFAULT, op = 1 for RANK (*), else a = the
    !>           rank expression; kids = statements).
    !>   N_SHAPE with ival = 1 (and no kids): assumed rank, x(..).
    !>   N_CASE: ival = 1 for CASE DEFAULT, a = N_ARGLIST of case values (expressions
    !>           or N_RANGE), kids = statements.
    !>   N_READ: kids = items, a = format (as for N_PRINT), b = unit or 0 for standard
    !>           input, c = IOSTAT= variable or 0, d = ADVANCE= expression or 0,
    !>           ival = SIZE= variable or 0, op = IOMSG= variable or 0.
    !>   N_IOCTL: OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE or FLUSH
    !>           (name = the statement's keyword); kids = N_KWARG specifiers, the
    !>           unit given by position becoming UNIT=.
    !>   N_WHERE: kids = N_ARM (a = mask, 0 for a plain ELSEWHERE; kids = statements).
    !>   N_FILE: kids = N_MODULE units, then the N_PROGRAM.
    !>   N_MODULE: name, kids = specification statements, then N_FUNCTION units;
    !>           d = N_ARGLIST of the submodules merged into it, or 0. A
    !>           submodule, as parsed (op = 1): a = N_NAME of its ancestor
    !>           module, b = N_NAME of its parent submodule or 0. The parser
    !>           merges each submodule into its module (merge_submodules), so
    !>           later stages see only modules.
    !>   N_FUNCTION: a function, or a subroutine when op = 1. name, ival = FN_ bits,
    !>           a = N_ARGLIST (kids = N_NAME dummies),
    !>           b = N_NAME result or 0, c = prefix base type or 0, d = prefix kind
    !>           expression or 0 (for TYPE(t) and CHARACTER, an N_NAME with name =
    !>           t, a = kind, b = length, ival = length flags), kids = statements.
    !>   N_USE: c = 1 for a submodule's USE copied into one of its procedures
    !>           (which the procedure's signature may not need: the module may
    !>           use the procedure's own module, and come later).
    !>   N_USE: name = module, ival = 1 for ONLY, op = 1 for INTRINSIC, kids = N_NAME
    !>           (name = local name, a = N_NAME of the module's name for a rename, or 0).
    !>   N_PROGRAM: name, kids = statements.
    !>   N_DECL: op = base type (name = the type's name for BASE_DERIVED),
    !>           a = kind expression (0 = default), b = DIMENSION shape or 0,
    !>           c = CHARACTER length expression (0 = 1, or see DECL_LEN_STAR and DECL_LEN_COLON),
    !>           ival = DECL_PARAMETER and DECL_ALLOCATABLE bits,
    !>           kids = N_ENTITY (name, a = initializer or 0, b = N_SHAPE or 0).
    !>   N_ASSIGN: a = target (N_NAME, or N_CALL for a subscripted array), b = value.
    !>   N_IF: kids = N_ARM (a = condition, 0 for ELSE; kids = statements);
    !>         ival 1 for a logical IF (IF (c) statement).
    !>   N_UNARY: op, a = operand; ival = 1 for a variable in parentheses, (x),
    !>     which is its value.
    !>   N_DO: name = construct name, a = N_NAME variable, b = start, c = end, d = step (0 = 1).
    !>   N_FORALL: name = construct name, a = N_FORALL_SPEC whose kids are the
    !>     index specifications (N_FORALL_SPEC: name, a = start, b = end, c =
    !>     stride or 0), b = mask or 0, kids = the statements.
    !>     The header N_FORALL_SPEC has ival = 1 when it gives a type, as in
    !>     (integer(8) :: i = 1:n), and b = the kind expression or 0.
    !>   N_DO_CONCURRENT: name = construct name, a = N_FORALL_SPEC header (as for
    !>     N_FORALL), b = mask or 0, c = N_LOCALITY or 0, kids = the statements.
    !>   N_LOCALITY: ival = 1 for DEFAULT(NONE); kids = N_NAME variables with
    !>     ival = LOC_LOCAL, LOC_LOCAL_INIT, LOC_SHARED or LOC_REDUCE, and for
    !>     REDUCE op = OP_ADD, OP_MUL, OP_AND, OP_OR, OP_EQV, OP_NEQV or RED_MAX,
    !>     RED_MIN, RED_IAND, RED_IOR, RED_IEOR.
    !>   N_FORALL_PUSH (made by the compiler): a = target element, b = value;
    !>     both are saved for a FORALL assignment done in two passes.
    !>   N_DO_WHILE: name = construct name, a = condition.  N_DO_FOREVER: name = construct name.
    !>   Loop bodies are kids.  N_EXIT/N_CYCLE: name = construct name or ''.
    !>   N_CALL_STMT: name = subroutine, kids = arguments (N_KWARG for keywords).
    !>   N_PRINT: kids = items, a = format expression (N_STR for a literal) or 0 for
    !>           list-directed output, b = unit expression or 0 for standard output,
    !>           c = IOSTAT= variable or 0, d = ADVANCE= expression or 0,
    !>           op = IOMSG= variable or 0; name = 'unformatted' for an unformatted
    !>           WRITE or READ, 'parens' for another written with a control list
    !>           (READ (*, *) and WRITE (*, *), which the backend keeps).
    !>   N_STOP: a = code (0 = none), b = QUIET= (0 = none), ival = 1 for ERROR
    !>           STOP, 2 for PAUSE.
    type :: node_t
        integer :: kind = 0, op = 0, line = 0, col = 0
        integer :: a = 0, b = 0, c = 0, d = 0
        integer(i8) :: ival = 0
        real(dp) :: rval = 0
        character(:), allocatable :: name
        integer, allocatable :: kids(:)
        integer :: nk = 0
        !> The statement label (0 for none); for READ and WRITE, an N_ARGLIST of
        !> N_KWARG branch specifiers (END=, ERR=, EOR=, ival = label) or 0.
        integer :: label = 0, branches = 0
        !> READ and WRITE: an N_ARGLIST of N_KWARG mode specifiers (DECIMAL=,
        !> SIGN=, ROUND=, DELIM=, BLANK=, PAD=, LEADING_ZERO=), or 0.
        !> N_FUNCTION: the NAME= expression of its BIND(C, NAME=...); of a
        !> BLOCK DATA, an N_NAME of its name (the unit's name is "block data
        !> n"); else 0.
        integer :: modes = 0
        !> N_PROGRAM, N_MODULE, N_FUNCTION: the line of the unit's END
        !> statement (with line, the unit's source lines, for backends).
        integer :: end_line = 0
    end type node_t

    type(node_t), allocatable :: nodes(:)
    integer :: count = 0

    !> `--complex-as-real`: the actual arguments (by line, column and name,
    !> which a second parse of the source keeps) that the compiler passed as
    !> arrays of the other type, for the Fortran backend, which converts
    !> them explicitly. dir = 1 a COMPLEX array as REAL, 2 a REAL array as
    !> COMPLEX; back when it is converted back after the call.
    type :: zarg_t
        integer :: line = 0, col = 0, dir = 0
        character(:), allocatable :: name
        logical :: back = .false.
    end type zarg_t
    type(zarg_t), allocatable :: zargs(:)
    integer :: nzargs = 0

    !> For -Wunused-label, from the parser: the statements that end a
    !> labeled DO loop (DO 10 I = ...), whose labels the loops use, which
    !> the tree does not keep; and the FORMAT statements (which have no node)
    !> that nothing in their unit refers to: label, line and column of each.
    integer, allocatable :: do_ends(:), unused_formats(:, :)
    integer :: ndo_ends = 0, nunused_formats = 0

contains
    !> Statement n ends a labeled DO loop (see do_ends).
    subroutine note_do_end(n)
        integer, value :: n
        integer, allocatable :: t(:)
        if (.not. allocated(do_ends)) allocate (do_ends(16))
        if (ndo_ends == size(do_ends)) then
            allocate (t(2*ndo_ends))
            t(1:ndo_ends) = do_ends
            call move_alloc(t, do_ends)
        end if
        ndo_ends = ndo_ends + 1
        do_ends(ndo_ends) = n
    end subroutine note_do_end

    !> The FORMAT statement with label lbl at line and col is never referred
    !> to (see unused_formats).
    subroutine note_unused_format(lbl, line, col)
        integer, value :: lbl, line, col
        integer, allocatable :: t(:, :)
        if (.not. allocated(unused_formats)) allocate (unused_formats(3, 16))
        if (nunused_formats == size(unused_formats, dim=2)) then
            allocate (t(3, 2*nunused_formats))
            t(:, 1:nunused_formats) = unused_formats
            call move_alloc(t, unused_formats)
        end if
        nunused_formats = nunused_formats + 1
        unused_formats(:, nunused_formats) = [lbl, line, col]
    end subroutine note_unused_format


    subroutine add_zarg(line, col, name, dir, back)
        integer, intent(in) :: line, col, dir
        character(*), intent(in) :: name
        logical, intent(in) :: back
        type(zarg_t), allocatable :: tmp(:)
        if (find_zarg(line, col, name) > 0) return
        if (.not. allocated(zargs)) allocate (zargs(8))
        if (nzargs == size(zargs)) then
            allocate (tmp(2*nzargs))
            tmp(1:nzargs) = zargs(1:nzargs)
            call move_alloc(tmp, zargs)
        end if
        nzargs = nzargs + 1
        zargs(nzargs) = zarg_t(line, col, dir, name, back)
    end subroutine add_zarg

    !> The record of the actual argument at line and col named name, or 0.
    integer function find_zarg(line, col, name) result(z)
        integer, intent(in) :: line, col
        character(*), intent(in) :: name
        do z = 1, nzargs
            if (zargs(z)%line == line .and. zargs(z)%col == col .and. zargs(z)%name == name) return
        end do
        z = 0
    end function find_zarg

    integer function new_node(kind, line, col) result(id)
        integer, value :: kind, line, col
        type(node_t), allocatable :: tmp(:)
        if (.not. allocated(nodes)) allocate (nodes(1024))
        if (count == size(nodes)) then
            allocate (tmp(2*size(nodes)))
            tmp(1:count) = nodes(1:count)
            call move_alloc(tmp, nodes)
        end if
        count = count + 1
        id = count
        nodes(id)%kind = kind
        nodes(id)%line = line
        nodes(id)%col = col
        nodes(id)%name = ''
    end function new_node

    !> Setters of a node's fields, for a value from a function that may add
    !> nodes. In `nodes(n)%a = new_node(...)` the compiler may take the address
    !> of `nodes(n)%a` before the call, and if the call grows `nodes` the value
    !> goes to the freed array and is lost; in `call set_a(n, new_node(...))`
    !> the value is computed before the setter indexes `nodes`.
    subroutine set_a(id, v)
        integer, value :: id, v
        nodes(id)%a = v
    end subroutine set_a

    !> Set field b of node id (see set_a).
    subroutine set_b(id, v)
        integer, value :: id, v
        nodes(id)%b = v
    end subroutine set_b

    !> Set field c of node id (see set_a).
    subroutine set_c(id, v)
        integer, value :: id, v
        nodes(id)%c = v
    end subroutine set_c

    !> Set field d of node id (see set_a).
    subroutine set_d(id, v)
        integer, value :: id, v
        nodes(id)%d = v
    end subroutine set_d

    !> Set the I/O modes list of node id (see set_a).
    subroutine set_modes(id, v)
        integer, value :: id, v
        nodes(id)%modes = v
    end subroutine set_modes

    !> Set the name of node id (see set_a).
    subroutine set_name(id, v)
        integer, value :: id
        character(*), intent(in) :: v
        nodes(id)%name = v
    end subroutine set_name

    !> Set kid i of node id (see set_a).
    subroutine set_kid(id, i, v)
        integer, value :: id, i, v
        nodes(id)%kids(i) = v
    end subroutine set_kid

    !> Remove the i-th kid of id (the others keep their order).
    subroutine drop_kid(id, i)
        integer, value :: id, i
        integer :: n
        n = nodes(id)%nk
        if (i < 1 .or. i > n) return
        nodes(id)%kids(i:n - 1) = nodes(id)%kids(i + 1:n)
        nodes(id)%nk = n - 1
    end subroutine drop_kid

    subroutine add_kid(parent, child)
        integer, value :: parent, child
        integer, allocatable :: tmp(:)
        associate (p => nodes(parent))
            if (.not. allocated(p%kids)) allocate (p%kids(4))
            if (p%nk == size(p%kids)) then
                allocate (tmp(2*size(p%kids)))
                tmp(1:p%nk) = p%kids(1:p%nk)
                call move_alloc(tmp, p%kids)
            end if
            p%nk = p%nk + 1
            p%kids(p%nk) = child
        end associate
    end subroutine add_kid

    pure integer function nkids(id)
        integer, value :: id
        nkids = nodes(id)%nk
    end function nkids

    pure integer function kid(id, i)
        integer, value :: id, i
        kid = nodes(id)%kids(i)
    end function kid

end module sf_ast
