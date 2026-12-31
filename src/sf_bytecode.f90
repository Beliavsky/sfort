! SPDX-License-Identifier: MIT
!> Register bytecode and typed storage layout.
!>
!> Values live in three banks of plain arrays: INTEGER values of every kind in
!> an int64 bank, REAL values of every kind in a real64 bank (REAL(4) values are
!> kept exactly representable as REAL(4)), and LOGICAL values in a logical bank.
!> Variables, constants and temporaries are slots in those banks; instructions
!> name slots directly. Each slot has a "defined" flag so that reads of undefined
!> variables are diagnosed.
!>
!> Arrays are numbered separately. The program records each array's bank, kind
!> and rank, and for an explicit-shape array its bounds and any initial values;
!> the VM holds the storage. Instructions name arrays by number.
module sf_bytecode
    use sf_base, only: i8, dp
    use sf_format, only: format_t
    implicit none
    private
    public :: frame_t, new_frame, dtab_t, int_list_t, native_arg_t, native_t, native_lib_t
    public :: program_t, string_t, array_meta_t, emit, patch_target, new_slot, const_slot, new_string, &
              new_array, new_format, add_optional, set_instr, prog, BANK_INT, BANK_REAL, BANK_LOGICAL, &
              BANK_CHAR, BANK_COMPLEX, MAX_RANK

    integer, parameter :: BANK_INT = 1, BANK_REAL = 2, BANK_LOGICAL = 3, BANK_CHAR = 4, BANK_COMPLEX = 5
    integer, parameter :: MAX_RANK = 15
    !> A CLASS(*) value is its dynamic type times ANY_SHIFT plus the object.
    !> The name of the slots of constants (constant_int, constant_real),
    !> which const_slot recognizes.
    character(*), parameter, public :: CONST_SLOT_NAME = '$const'

    !> -finit-integer=, -finit-real=, -finit-logical=, -finit-character=
    !> (and -finit-local-zero, all four): the value local variables start
    !> with, for each bank given one, instead of being undefined. COMPLEX
    !> takes the REAL value for both its parts.
    logical, public :: finit_int = .false., finit_real = .false., finit_log = .false., finit_char = .false.
    integer(i8), public :: finit_ival = 0
    real(dp), public :: finit_rval = 0
    logical, public :: finit_lval = .false.
    integer, public :: finit_cval = 0
    !> `-fno-automatic`: the locals of procedures neither RECURSIVE nor PURE
    !> keep their values between calls, as if SAVE.
    logical, public :: no_automatic = .false.
    public :: finit_bank, finit_static
    integer(i8), parameter, public :: ANY_SHIFT = 4294967296_i8
    !> Rows of CLASS(*) values from VIEW_ROW up are views: ANY_SHIFT + the
    !> view's handle (<= 0).
    integer(i8), parameter, public :: VIEW_ROW = ANY_SHIFT/2

    !> Opcodes. Fields: d = destination slot, a/b/c = operand slots or targets,
    !> k = kind of the operation's type (4 or 8) where it matters.
    integer, parameter, public :: &
        OP_HALT = 0, OP_JMP = 1, OP_JMPF = 2, OP_JMPT = 3, OP_NOP = 4, &
        OP_MOVI = 10, OP_MOVR = 11, OP_MOVL = 12, OP_MOVX = 13, &
        OP_IADD = 20, OP_ISUB = 21, OP_IMUL = 22, OP_IDIV = 23, OP_IPOW = 24, OP_INEG = 25, &
        OP_IABS = 26, OP_IMOD = 27, OP_IMODULO = 28, OP_IMIN = 29, OP_IMAX = 30, OP_ISIGN = 31, &
        OP_ILT = 40, OP_ILE = 41, OP_IGT = 42, OP_IGE = 43, OP_IEQ = 44, OP_INE = 45, &
        OP_RLT = 46, OP_RLE = 47, OP_RGT = 48, OP_RGE = 49, OP_REQ = 50, OP_RNE = 51, &
        OP_RADD = 60, OP_RSUB = 61, OP_RMUL = 62, OP_RDIV = 63, OP_RPOW = 64, OP_RPOWI = 65, &
        OP_RNEG = 66, OP_RABS = 67, OP_RMOD = 68, OP_RMODULO = 69, OP_RMIN = 70, OP_RMAX = 71, &
        OP_RSIGN = 72, OP_RATAN2 = 73, &
        OP_RFUNC = 80, &
        OP_CVT_I_I = 90, OP_CVT_I_R = 91, OP_CVT_R_R = 92, OP_CVT_R_I = 93, &
        OP_NINT = 94, OP_FLOOR = 95, OP_CEILING = 96, &
        OP_LNOT = 100, OP_LEQV = 101, OP_LNEQV = 102, &
        OP_DO_TRIP = 110, OP_DO_TEST = 111, OP_DO_NEXT = 112, &
        OP_PRINT_BEGIN = 120, OP_PRINT_INT = 121, OP_PRINT_REAL = 122, OP_PRINT_LOGICAL = 123, &
        OP_PRINT_STR = 124, OP_PRINT_END = 125, OP_PRINT_ARRAY = 126, OP_PRINT_COMPLEX = 127, &
        OP_STOP = 130, OP_CALL_INTRINSIC = 140, &
        ! arrays: allocation and shape
        OP_ADIM = 150, OP_ALLOC = 151, OP_DEALLOC = 152, OP_ALLOCATED = 153, &
        OP_SHAPE_LIKE = 154, OP_REALLOC_LIKE = 155, OP_CONFORM = 156, OP_AFILL = 157, &
        OP_ACOPY = 158, &
        ! arrays: element loops and access by linear (0-based) index
        OP_ALOOP_INIT = 160, OP_ALOOP_NEXT = 161, OP_ALOAD = 162, OP_ASTORE = 163, &
        OP_SUBSCRIPT = 164, OP_ALOADX = 165, OP_ASTOREX = 166, &
        ! arrays: sections
        OP_SEC_BEGIN = 170, OP_SEC_SCALAR = 171, OP_SEC_RANGE = 172, OP_SEC_VECTOR = 173, &
        OP_SEC_GET = 174, OP_SEC_SET = 175, OP_SEC_SHAPE = 176, OP_SEC_GETX = 177, OP_SEC_SETX = 178, &
        ! arrays: intrinsics done natively
        OP_SIZE = 180, OP_LBOUND = 181, OP_UBOUND = 182, OP_BOUNDS_ARRAY = 183, &
        OP_REDUCE_DIM = 184, OP_LIN_TO_SUB = 185, OP_MATMUL = 186, OP_TRANSPOSE = 187, &
        OP_RESHAPE = 188, &
        ! arrays: constructors
        OP_ACON_BEGIN = 190, OP_ACON_PUSH = 191, OP_ACON_APPEND = 192, OP_ACON_END = 193, &
        ! arrays: procedure arguments and results
        OP_AFREE = 194, OP_BIND = 195, OP_TAKE = 196, OP_AUNDEF = 197, OP_UNBIND = 198, &
        ! arrays: more transformational intrinsics
        OP_ACON_PAD = 199, OP_SPREAD = 189, OP_CSHIFT = 179, OP_EOSHIFT = 169, &
        ! explicit-shape and assumed-size dummy arrays (sequence association)
        OP_BIND_AT = 200, OP_UNBIND_AT = 201, OP_REBOUND = 202, &
        ! a READ error that END=/ERR=/EOR= labels do not handle
        OP_IORAISE = 203, &
        ! pointers: nullify, associate with an array, a scalar slot, an element
        ! or the current section, ASSOCIATED with a target, DEALLOCATE
        OP_PNULLIFY = 204, OP_PASSOC = 205, OP_PASSOC_SLOT = 206, OP_PASSOC_ELEM = 207, OP_PASSOC_SEC = 208, &
        OP_PASSOC_TEST = 209, OP_PDEALLOC = 242, &
        ! heaps of objects of a derived type: a leaf array grows to ib(b) objects
        OP_HEAP_GROW = 243, &
        ! objects of a hierarchy of types: a new object (d = handle slot, a =
        ! the root type, b = the count slot), free one (b = handle slot), and
        ! a call through dispatch table a by the dynamic type in slot b
        OP_HALLOC = 244, OP_HFREE = 245, OP_DISPATCH = 246, &
        ! copy object ib(c) into object ib(b) (all columns of root type a)
        OP_HROW_COPY = 247, &
        ! CLASS(*) values: type * 2**32 + object; free one (a = slot), copy one
        ! (d = new value, a = slot)
        OP_ANY_FREE = 248, OP_ANY_CLONE = 249, &
        ! procedures
        OP_CALL = 210, OP_RET = 211, OP_UNDEF = 212, OP_RESULT_DEF = 213, &
        OP_FRAME_SAVE = 214, OP_FRAME_RESTORE = 215, OP_AMOVE = 216, OP_ASSIGN_ALLOC = 217, OP_CDEFINED = 218, &
        ! CHARACTER
        OP_CMOV = 220, OP_CSET = 221, OP_CINIT = 222, OP_CCAT = 223, OP_CCMP = 224, &
        OP_SUBSTR = 225, OP_CSETSUB = 226, OP_CFUNC = 227, OP_ALEN = 228, OP_ACLEN = 229, &
        ! input
        OP_READ_BEGIN = 230, OP_READ_INT = 231, OP_READ_REAL = 232, OP_READ_LOG = 233, &
        OP_READ_CHAR = 234, OP_READ_ARRAY = 235, OP_READ_END = 236, OP_READ_OPTS = 237, OP_WRITE_OPTS = 238, &
        OP_READ_COMPLEX = 239, &
        ! COMPLEX (k = kind): arithmetic, comparison, construction from REAL
        ! parts (OP_ZCMPLX: a = real part, b = imaginary part or 0), conversion
        ! from INTEGER and between kinds, parts, ABS, CONJG, functions (c = F_)
        OP_ZADD = 250, OP_ZSUB = 251, OP_ZMUL = 252, OP_ZDIV = 253, OP_ZPOW = 254, OP_ZPOWI = 255, &
        OP_ZNEG = 256, OP_ZEQ = 257, OP_ZNE = 258, OP_ZCMPLX = 259, OP_ZCVT_I = 260, OP_ZCVT_Z = 261, &
        OP_ZREAL = 262, OP_ZIMAG = 263, OP_ZABS = 264, OP_ZCONJG = 265, OP_ZFUNC = 266, OP_MOVZ = 267, &
        ! d (logical) = whether the handle in slot a is 0, to be allocated; if
        ! not, STAT= slot b gets 5014 or (b = 0) the error is message c
        OP_HCHECK = 268, &
        ! a call through a procedure dummy or pointer: a = the slot with the
        ! procedure's number, b = the table of the interface, c = message
        OP_CALLP = 269, &
        ! the body of a native procedure: a = its number in prog%natives, or 0
        ! when it cannot be called (b = the message)
        OP_NATIVE = 270, &
        ! INTEGER bit intrinsics on kind k: d = f(a, b), c = BI_ selector
        ! (b unused by the one-argument ones); IBITS(a, b, c) and
        ! ISHFTC(a, b, size c); the REAL model and other REAL functions with
        ! two arguments (c = MD_ selector, see model_op in sf_vm)
        OP_IBIT = 271, OP_IBITS = 272, OP_ISHFTC = 273, OP_RMODEL = 274, &
        ! boxes, the ALLOCATABLE array components of the elements of arrays of
        ! structures: array a holds box numbers (0 for unallocated); window
        ! d is bound to the box of element ib(b) + 1 of a, and written back
        ! to it if changed; a deep copy of the boxes of array a into array d;
        ! every box of array a released (all unallocated, as for INTENT(OUT))
        OP_BOX_BIND = 275, OP_BOX_UNBIND = 276, OP_BOX_COPY = 277, OP_BOX_CLEAR = 278, &
        ! the rank of array a at run time (of an assumed-rank dummy, its actual's)
        OP_RANK = 279, &
        ! TRANSFER: the bytes of array a as rank-1 array d (its type), of SIZE
        ! ib(b) elements (b = 0: as many as a's bytes fill, or 1 when c = 1);
        ! k = slot of the element length of a CHARACTER result
        OP_TRANSFER = 280, &
        ! ATAN2D and ATAN2PI (F2023), as OP_RATAN2
        OP_RATAN2D = 281, OP_RATAN2PI = 282, &
        ! An operation on REAL(16) values, which the COMPLEX bank holds (their
        ! bits): k = the REAL operation (OP_RADD, OP_RFUNC, OP_RLT, ...;
        ! emit makes OP_QUAD of one with k = 16), d, a, b, c as for it. Of
        ! a REAL(16) operand, OP_CVT_R_R (c = the result's kind, 4 or 8),
        ! OP_CVT_R_I, OP_NINT, OP_FLOOR and OP_CEILING (c = the INTEGER kind)
        OP_QUAD = 297, &
        ! Pass one of a FORALL assignment to a section: the storage offset of
        ! each element of the current section (OP_SEC_BEGIN ...) appended to
        ! array constructor d, and its value to array constructor a: from
        ! array b, of the section's shape, or (b = 0) the scalar in slot c
        OP_SEC_OFFSETS = 298, &
        ! An operation on COMPLEX(16) values, which the CHARACTER bank holds
        ! (their 32 bytes): k = the COMPLEX operation (OP_ZADD ... OP_ZFUNC;
        ! emit makes OP_CQUAD of one with k = 16), d, a, b, c as for it, its
        ! REAL parts and results REAL(16). OP_ZCVT_Z: c = 0, d = COMPLEX(16)
        ! of COMPLEX(4) or (8) a; c = 4 or 8, d = COMPLEX(c) of COMPLEX(16) a.
        OP_CQUAD = 299, &
        ! If slot a (of bank b) is not defined: slot d of bank k (when d > 0)
        ! becomes not defined, and execution goes to c (an assignment that
        ! only copies a variable, converted, copying its being undefined)
        OP_SKIP_UNDEF = 300, &
        ! TOKENIZE (F2023): rank-1 array d becomes the tokens (c = 1), the
        ! separators (2), or the first (3) or last (4) positions of the
        ! tokens of the string in slot a, delimited by characters of slot b
        OP_TOKENIZE = 283, &
        ! A mode for the next READ or WRITE statement: a = IO_DECIMAL ...
        ! IO_LEADING_ZERO, b = slot of its CHARACTER value
        OP_IO_MODE = 284, &
        ! NAMELIST: OP_NML_ITEM gives an object of the group of the next READ
        ! or WRITE (a = slot of its name, b = its slot, or its array when
        ! c has 1; c has 2 for a deferred-length CHARACTER scalar; k = its
        ! bank times 100 plus its kind); OP_NML_WRITE and OP_NML_READ (a =
        ! slot of the group's name)
        ! write or read the group
        OP_NML_ITEM = 285, OP_NML_WRITE = 286, OP_NML_READ = 287, &
        ! MAXLOC (c = 1), MINLOC (2) or FINDLOC (3) along dimension ib(b) of
        ! array a, into array d; OP_LOC_OPTS first: a = MASK array or 0, b =
        ! VALUE slot (FINDLOC), c = 1 for BACK=.true., k = a scalar MASK slot
        OP_LOC_DIM = 288, OP_LOC_OPTS = 289, &
        ! Before OP_CSHIFT or OP_EOSHIFT: a = array of the shifts, b = array
        ! of the boundaries (EOSHIFT), each one per line along DIM, or 0
        OP_SHIFT_OPTS = 290, &
        ! BESSEL_JN(N1, N2, X) (k = 10*kind) or BESSEL_YN (k = 10*kind + 1):
        ! array d of the values for orders ib(a) to ib(b) at rb(c); k + 1000 for
        ! constant arguments, which gfortran folds by its own recurrence
        OP_BESSEL3 = 291, &
        ! OUT_OF_RANGE(X, MOLD [, ROUND]) (F2018): LOGICAL d for the value in
        ! slot a (c = its kind, plus 100 if REAL), MOLD's kind k (plus 100 if
        ! REAL), b = the ROUND slot or 0
        OP_OUT_OF_RANGE = 292, &
        ! Array a filled with the elements of array b, over and over (the
        ! array default of a component, for each object of an array)
        OP_AFILL_PAT = 293, &
        ! A run-time error with the message in CHARACTER slot a
        OP_FAIL_MSG = 294, &
        ! --complex-as-real: COMPLEX array a as REAL array d of twice its
        ! elements (real and imaginary parts in turn), or the reverse; k = 1
        ! COMPLEX a into new REAL d, 2 REAL a back into COMPLEX d, 3 REAL a
        ! into new COMPLEX d, 4 COMPLEX a back into REAL d
        OP_ZASREAL = 295, &
        ! A view of a structure of type a that is not an object of a heap
        ! (p => x%c): its handle, negative, into slot d; b = the first of c
        ! array pointers, one for each column of prog%view_cols(a), each
        ! associated with that component of the structure
        OP_VIEW = 296, &
        ! file control: OP_IOSPEC gives a specifier, OP_IOCTL runs the statement
        OP_IOSPEC = 240, OP_IOCTL = 241

    !> Specifiers of OPEN, CLOSE, INQUIRE and the positioning statements (field
    !> a of OP_IOSPEC; b is the slot), and the statements (field a of OP_IOCTL).
    integer, parameter, public :: IO_UNIT = 1, IO_NEWUNIT = 2, IO_FILE = 3, IO_STATUS = 4, IO_ACTION = 5, &
                                  IO_POSITION = 6, IO_FORM = 7, IO_ACCESS = 8, IO_IOSTAT = 9, IO_IOMSG = 10, &
                                  IO_EXIST = 11, IO_OPENED = 12, IO_NUMBER = 13, IO_NAME = 14, &
                                  IO_READ = 15, IO_WRITE = 16, IO_READWRITE = 17, IO_SEQUENTIAL = 18, &
                                  IO_DIRECT = 19, IO_FORMATTED = 20, IO_UNFORMATTED = 21, IO_STREAM = 22, &
                                  IO_SIZE = 23, IO_POS = 24, IO_RECL = 25, &
                                  IO_DECIMAL = 26, IO_SIGN = 27, IO_ROUND = 28, IO_DELIM = 29, &
                                  IO_PAD = 30, IO_BLANK = 31, IO_LEADING_ZERO = 32, &
                                  IO_NEXTREC = 33, IO_NAMED = 34, IO_ENCODING = 35, IO_PENDING = 36, &
                                  IO_ASYNCHRONOUS = 37, IO_NSPEC = 37
    !> The connection modes, IO_DECIMAL to IO_LEADING_ZERO (OPEN, INQUIRE, and
    !> for one statement, READ and WRITE with OP_IO_MODE).
    integer, parameter, public :: IO_MODE1 = IO_DECIMAL, IO_MODE2 = IO_LEADING_ZERO
    integer, parameter, public :: IOC_OPEN = 1, IOC_CLOSE = 2, IOC_INQUIRE = 3, IOC_REWIND = 4, &
                                  IOC_BACKSPACE = 5, IOC_ENDFILE = 6, IOC_FLUSH = 7
    !> Field c of OP_PRINT_BEGIN: bits for an internal WRITE, a unit given by
    !> the slot in k (otherwise k is the unit), and ADVANCE='NO'.
    !> PB_UNFORMATTED: an unformatted WRITE (an unformatted READ has format
    !> number -1 in OP_READ_BEGIN).
    integer, parameter, public :: PB_INTERNAL = 1, PB_UNIT_SLOT = 2, PB_NO_ADVANCE = 4, PB_UNFORMATTED = 8

    !> OP_RFUNC selects an elemental REAL function with field c.
    integer, parameter, public :: F_SQRT = 1, F_EXP = 2, F_LOG = 3, F_LOG10 = 4, F_SIN = 5, &
                                  F_COS = 6, F_TAN = 7, F_ASIN = 8, F_ACOS = 9, F_ATAN = 10, &
                                  F_SINH = 11, F_COSH = 12, F_TANH = 13, F_AINT = 14, F_ANINT = 15, &
                                  F_ASINH = 16, F_ACOSH = 17, F_ATANH = 18, F_ERF = 19, F_ERFC = 20, &
                                  F_ERFC_SCALED = 21, F_GAMMA = 22, F_LOG_GAMMA = 23, F_BESSEL_J0 = 24, &
                                  F_BESSEL_J1 = 25, F_BESSEL_Y0 = 26, F_BESSEL_Y1 = 27, &
                                  F_SIND = 28, F_COSD = 29, F_TAND = 30, F_ASIND = 31, F_ACOSD = 32, &
                                  F_ATAND = 33, F_SINPI = 34, F_COSPI = 35, F_TANPI = 36, F_ASINPI = 37, &
                                  F_ACOSPI = 38, F_ATANPI = 39
    !> F_FOLD + one of F_SIND ... F_ATANPI, F_EXP ... F_TANH or F_ASINH ...
    !> F_ERFC (or field c = 1 of OP_RATAN2D and OP_RATAN2PI): of constant
    !> arguments, so correctly rounded, as gfortran folds them (its run-time
    !> library's values often differ in the last bit).
    integer, parameter, public :: F_FOLD = 100
    !> OP_IBIT selects a bit intrinsic with field c; those from BI_BTEST on
    !> give LOGICAL results.
    integer, parameter, public :: BI_IAND = 1, BI_IOR = 2, BI_IEOR = 3, BI_ISHFT = 4, BI_IBSET = 5, &
                                  BI_IBCLR = 6, BI_NOT = 7, BI_POPCNT = 8, BI_POPPAR = 9, BI_LEADZ = 10, &
                                  BI_TRAILZ = 11, BI_IDIM = 12, BI_SHIFTL = 13, BI_SHIFTR = 14, &
                                  BI_SHIFTA = 15, BI_MASKL = 16, BI_MASKR = 17, &
                                  BI_BTEST = 30, BI_BGE = 31, BI_BGT = 32, BI_BLE = 33, BI_BLT = 34
    !> OP_RMODEL selects with field c: one REAL argument (FRACTION, SPACING,
    !> RRSPACING; EXPONENT gives an INTEGER), a REAL and an INTEGER (SCALE,
    !> SET_EXPONENT), two REALs (NEAREST, DIM, HYPOT), or an INTEGER order a
    !> and a REAL b (BESSEL_JN, BESSEL_YN).
    integer, parameter, public :: MD_FRACTION = 1, MD_EXPONENT = 2, MD_SCALE = 3, MD_SET_EXPONENT = 4, &
                                  MD_NEAREST = 5, MD_SPACING = 6, MD_RRSPACING = 7, MD_DIM = 8, &
                                  MD_HYPOT = 9, MD_BESSEL_JN = 10, MD_BESSEL_YN = 11
    !> OP_CALL_INTRINSIC selects an intrinsic subroutine with field c; d is the slot it sets.
    !> RANDOM_SEED's SIZE, PUT and GET, and DATE_AND_TIME (S_DT_NOW reads the
    !> clock once; the others give its parts) take d as a slot, or for PUT,
    !> GET and VALUES as an array.
    integer, parameter, public :: S_RANDOM_NUMBER = 1, S_RANDOM_SEED = 2, S_CPU_TIME = 3, &
                                  S_CLOCK_COUNT = 4, S_CLOCK_RATE = 5, S_CLOCK_MAX = 6, &
                                  S_SEED_SIZE = 7, S_SEED_PUT = 8, S_SEED_GET = 9, S_DT_NOW = 10, &
                                  S_DT_DATE = 11, S_DT_TIME = 12, S_DT_ZONE = 13, S_DT_VALUES = 14, &
                                  S_GETCWD = 15, S_GETCWD_STATUS = 16, S_ARG_COUNT = 17, S_ARG_VALUE = 18, &
                                  S_ARG_LENGTH = 19, S_ARG_STATUS = 20, S_CMD_VALUE = 21, S_CMD_LENGTH = 22, &
                                  S_CMD_STATUS = 23, S_ENV_VALUE = 24, S_ENV_LENGTH = 25, S_ENV_STATUS = 26, &
                                  S_EXEC_RUN = 27, S_EXEC_EXIT = 28, S_EXEC_CMDSTAT = 29, S_EXEC_MSG = 30, &
                                  S_NORM2 = 31, S_CONTIG_ARR = 32, S_CONTIG_SEC = 33, S_DENSE = 34, &
                                  S_ENUM_MAKE = 35, S_ENUM_NEXT = 36, S_ENUM_PREV = 37, S_EXEC_WAIT = 38, &
                                  S_ARR_TYPE = 39, S_ARR_SET_DT = 64, S_ARR_SET_TYPE = 65, &
                                  S_ARR_TYPE_LIKE = 66, S_ARR_ASSIGN_ANY = 67
    !> C pointers (ISO_C_BINDING), whose values are addresses in sfort's own
    !> storage: S_CLOC_SLOT, d = the address of slot a of bank b; S_CLOC_ELEM,
    !> d = the address of element ib(b) (0-based) of array a; S_CF_POINTER,
    !> pointer array d associated with the address in slot a, of rank b (0:
    !> a scalar pointer) with the bounds given by OP_ADIM. k is the type code
    !> (bank*32 + kind) of the object, or of the pointer.
    integer, parameter, public :: S_CLOC_SLOT = 68, S_CLOC_ELEM = 69, S_CF_POINTER = 70
    !> `S_EXTENDS`: LOGICAL d = whether dynamic type ib(a) (a derived type, 0
    !> for none) is mold's, ib(b), or an extension of it (always, when b is
    !> 0: an unallocated CLASS(*) mold), as EXTENDS_TYPE_OF gives it.
    integer, parameter, public :: S_EXTENDS = 71
    !> `S_PROC_VALUE`: INTEGER d = procedure value ib(a), a forward one (-k,
    !> the default of a procedure pointer component naming a procedure
    !> declared later) replaced by its procedure, prog%pfwd(k).
    integer, parameter, public :: S_PROC_VALUE = 72
    !> `S_BACKTRACE`: gfortran's extension BACKTRACE: the source line of each
    !> active call, innermost first, on standard error.
    integer, parameter, public :: S_BACKTRACE = 73
    !> gfortran's extensions IRAND and RAND (d = the INTEGER or REAL result;
    !> b = 1 when FLAG, slot a, is given) and SRAND (a = the seed): Park and
    !> Miller's generator, as libgfortran's, so the numbers are gfortran's.
    integer, parameter, public :: S_IRAND = 74, S_RAND = 75, S_SRAND = 76
    !> gfortran's time extensions. `S_GNU_CLOCK`, by b: 1 ETIME and 2 DTIME
    !> (REAL d = user plus system CPU time; the two are parts 1 and 2), 3
    !> TIME (INTEGER d = seconds since 1970), 4 LTIME and 5 GMTIME of time
    !> ib(a) (parts 1 to 9, as C's struct tm), 6 ITIME (hour, minute, second)
    !> and 7 IDATE (day, month, year). `S_GNU_PART`: d = part b of the last
    !> S_GNU_CLOCK, REAL when k = 4. `S_GNU_CTIME`: CHARACTER d = CTIME of
    !> time ib(a), or of now (FDATE) when b = 1. `S_GNU_SLEEP`: ib(a)
    !> seconds. `S_GNU_ABORT`: ABORT.
    integer, parameter, public :: S_GNU_CLOCK = 77, S_GNU_PART = 78, S_GNU_CTIME = 79, S_GNU_SLEEP = 80, &
                                  S_GNU_ABORT = 81
    !> gfortran's LOC, INTEGER(8) d: of slot a in bank b (`S_LOC_SLOT`), or of
    !> element ib(b) (from 0) of array a (`S_LOC_ELEM`). The address of
    !> sfort's storage, scaled from the bank's element size to k bytes (the
    !> object's own; 0 not to scale), so that elements are k apart as in
    !> gfortran, and two names of the same storage have the same LOC.
    integer, parameter, public :: S_LOC_SLOT = 82, S_LOC_ELEM = 83
    !> The dynamic type of a CLASS(*) array of handles to objects of derived
    !> type dt, as S_ARR_TYPE gives it: ANY_ARR_DT + dt (codes of intrinsic
    !> types, bank*32 + kind, are smaller).
    integer, parameter, public :: ANY_ARR_DT = 4096
    !> `IEEE_ARITHMETIC`: a (and b) are REAL arguments of kind k. Classes are
    !> ordinals: 1 signaling NaN, 2 quiet NaN, 3 -Inf, 4 negative normal,
    !> 5 negative subnormal, 6 -0, 7 +0, 8 positive subnormal, 9 positive
    !> normal, 10 +Inf, 11 other. S_IEEE_FMA_C keeps the C of the IEEE_FMA
    !> that follows it.
    integer, parameter, public :: S_IEEE_IS_NAN = 40, S_IEEE_IS_FINITE = 41, S_IEEE_IS_NEGATIVE = 42, &
                                  S_IEEE_IS_NORMAL = 43, S_IEEE_SIGNBIT = 44, S_IEEE_UNORDERED = 45, &
                                  S_IEEE_CLASS = 46, S_IEEE_VALUE = 47, S_IEEE_COPY_SIGN = 48, &
                                  S_IEEE_NEXT_AFTER = 49, S_IEEE_LOGB = 50, S_IEEE_SCALB = 51, S_IEEE_REM = 52, &
                                  S_IEEE_RINT = 53, S_IEEE_FMA_C = 54, S_IEEE_FMA = 55, S_IEEE_MAX_NUM = 56, &
                                  S_IEEE_MIN_NUM = 57, S_IEEE_MAX_NUM_MAG = 58, S_IEEE_MIN_NUM_MAG = 59, &
                                  S_IEEE_MAX = 60, S_IEEE_MIN = 61, S_IEEE_MAX_MAG = 62, S_IEEE_MIN_MAG = 63
    !> OP_REDUCE_DIM selects a reduction with field c.
    integer, parameter, public :: R_SUM = 1, R_PRODUCT = 2, R_MAXVAL = 3, R_MINVAL = 4, &
                                  R_COUNT = 5, R_ANY = 6, R_ALL = 7, R_NORM2 = 8, &
                                  R_IANY = 9, R_IALL = 10, R_IPARITY = 11, R_PARITY = 12
    !> OP_CFUNC selects a CHARACTER intrinsic with field c.
    integer, parameter, public :: CF_LEN = 1, CF_LEN_TRIM = 2, CF_TRIM = 3, CF_ADJUSTL = 4, CF_ADJUSTR = 5, &
                                  CF_INDEX = 6, CF_SCAN = 7, CF_VERIFY = 8, CF_REPEAT = 9, CF_ACHAR = 10, &
                                  CF_IACHAR = 11, CF_LGE = 12, CF_LGT = 13, CF_LLE = 14, CF_LLT = 15, &
                                  CF_CHAR = 16, CF_SPLIT = 17, CF_FIT = 18, CF_CHAR_KIND = 19
    !> OP_BOUNDS_ARRAY selects LBOUND, UBOUND or SHAPE with field c.
    integer, parameter, public :: B_LBOUND = 1, B_UBOUND = 2, B_SHAPE = 3

    !> An array known to the compiler. Storage is created by the VM: at startup
    !> for a static (explicit-shape) array, by ALLOCATE for an allocatable one,
    !> and on demand for a temporary.
    type :: array_meta_t
        character(:), allocatable :: name          !! '' for temporaries
        integer :: bank = 0, kind = 0, rank = 0
        logical :: is_allocatable = .false., is_static = .false., is_temp = .false.
        !> An array whose elements are not tracked as defined or not: storage
        !> that EQUIVALENCE lays arrays over (of a COMMON block, or an array),
        !> which several descriptors share.
        logical :: untracked = .false.
        logical :: has_init = .false.
        !> A static local array that -finit-... sets at the start of the run.
        logical :: finit = .false.
        !> A POINTER: its storage belongs to its target (or to an ALLOCATE).
        logical :: is_pointer = .false.
        !> An ALLOCATABLE scalar, kept as an array of one element.
        logical :: is_scalar = .false.
        !> A column of a heap of objects holding box numbers (an ALLOCATABLE
        !> component of each object): freeing an object releases its box, and
        !> copying an object copies the box.
        logical :: boxes = .false.
        !> A column of boxes of handles (an ALLOCATABLE array component of the
        !> type's own type): the root type of the objects, which copying an
        !> object copies and freeing it frees; or 0.
        integer :: own_root = 0
        !> An assumed-rank dummy, x(..): bound with the rank of the actual.
        logical :: assumed_rank = .false.
        !> A CLASS(*) array dummy: bound, it takes the bank, kind and length of
        !> its actual argument, which are its dynamic type.
        logical :: any_type = .false.
        !> A view of another array (a CLASS(*) array as one of its type): bound,
        !> it keeps that array's lower bounds.
        logical :: keep_bounds = .false.
        !> CHARACTER arrays: the length of each element, or -1 when elements
        !> keep their own length (temporaries, deferred length).
        integer :: clen = -1
        integer(i8) :: lo(MAX_RANK) = 1, ext(MAX_RANK) = 0
        !> Initial values of an initialized or PARAMETER array, in array element order.
        integer(i8), allocatable :: iv(:)
        real(dp), allocatable :: rv(:)
        logical, allocatable :: lv(:)
        type(string_t), allocatable :: sv(:)
        complex(dp), allocatable :: zv(:)
    end type array_meta_t

    type :: string_t
        character(:), allocatable :: s
    end type string_t

    !> The frame of a recursive procedure: the slots of each bank and the arrays
    !> it uses (index ranges lo:hi), saved and restored around a recursive call.
    type :: frame_t
        integer :: ilo = 1, ihi = 0, rlo = 1, rhi = 0, llo = 1, lhi = 0, clo = 1, chi = 0, alo = 1, ahi = 0
        integer :: zlo = 1, zhi = 0
        !> SAVE variables in the frame, shared by all activations: kept as they
        !> are when a frame is restored (keep_bank(k) is the bank of slot
        !> keep_at(k), or 0 for array keep_at(k)).
        integer, allocatable :: keep_bank(:), keep_at(:)
    end type frame_t

    type :: int_list_t
        integer, allocatable :: v(:)
    end type int_list_t

    !> A dispatch table: the entry for each dynamic type (by type number; 0 for
    !> none), and what it is for, for the error message.
    type :: dtab_t
        integer, allocatable :: pc(:)
        character(:), allocatable :: what
    end type dtab_t

    !> A procedure of a native module, compiled by gfortran into a library and
    !> called through a wrapper "symbol" that takes an array of addresses (the
    !> storage of each dummy argument, then of the result) and an array of the
    !> extents of the array arguments. For each argument: its bank, its slot
    !> or array number, rank, presence slot (OPTIONAL) or 0, and intent (1 in,
    !> 2 out, 3 in out or none).
    type :: native_arg_t
        character(:), allocatable :: name
        integer :: bank = 0, store = 0, rank = 0, pres = 0, intent = 3
    end type native_arg_t
    type :: native_t
        character(:), allocatable :: name, symbol
        integer :: lib = 0
        type(native_arg_t), allocatable :: args(:)
    end type native_t
    !> A library: the name of its native module and its complete source.
    type :: native_lib_t
        !> The library's source; flags, options for building it (for a
        !> module of a gfortran module file: -I its directory, the link
        !> options).
        character(:), allocatable :: name, source, flags
    end type native_lib_t

    type :: program_t
        integer :: nc = 0
        integer, allocatable :: op(:), d(:), a(:), b(:), c(:), k(:), line(:), col(:)
        !> Slot counts and initial state of each bank.
        integer :: ni = 0, nr = 0, nl = 0, ncs = 0
        integer(i8), allocatable :: iinit(:)
        real(dp), allocatable :: rinit(:)
        logical, allocatable :: linit(:)
        type(string_t), allocatable :: cinit(:)
        logical, allocatable :: idef(:), rdef(:), ldef(:), cdef(:)
        ! Variable name of each slot, '' for constants and temporaries.
        type(string_t), allocatable :: iname(:), rname(:), lname(:), cname(:)
        !> The COMPLEX bank.
        integer :: nz = 0
        complex(dp), allocatable :: zinit(:)
        logical, allocatable :: zdef(:)
        type(string_t), allocatable :: zname(:)
        type(string_t), allocatable :: strings(:)
        integer :: ns = 0
        type(array_meta_t), allocatable :: arrays(:)
        integer :: narr = 0
        ! Formats of formatted output statements, parsed at compile time.
        type(format_t), allocatable :: formats(:)
        integer :: nfmt = 0
        !> OPTIONAL dummy arguments: bank (0 for an array), slot or array
        !> number, and presence slot, for diagnosing use of an absent one.
        integer, allocatable :: opt_bank(:), opt_store(:), opt_pres(:)
        integer :: nopt = 0
        type(frame_t), allocatable :: frames(:)
        integer :: nframes = 0
        type(dtab_t), allocatable :: dtabs(:)
        integer :: ndtabs = 0
        ! Tables of entries by procedure number, one per interface called
        ! through a procedure dummy or pointer.
        type(dtab_t), allocatable :: ptabs(:)
        ! Names of the derived types (by number), for messages.
        type(string_t), allocatable :: type_names(:)
        ! The arrays of each hierarchy of types (by root type), for copies.
        type(int_list_t), allocatable :: hier(:)
        !> The heap columns of the components of each type that views are
        !> made of (OP_VIEW), in the order of the view's array pointers.
        type(int_list_t), allocatable :: view_cols(:)
        !> The array through which an access to a view's component goes.
        integer :: view_scratch = 0
        !> The root type of each type, and the object count slot of each root.
        integer, allocatable :: type_root(:), root_count(:)
        !> The parent type of each type (0 for none), for S_EXTENDS.
        integer, allocatable :: type_parent(:)
        !> The procedures of forward procedure values -k (see S_PROC_VALUE).
        integer, allocatable :: pfwd(:)
        ! Native procedures and the libraries holding them.
        type(native_t), allocatable :: natives(:)
        integer :: nnative = 0
        type(native_lib_t), allocatable :: libs(:)
        integer :: nlibs = 0
    end type program_t

    type(program_t), target :: prog

contains

    integer function emit(op, d, a, b, c, k, line, col) result(pc)
        integer, intent(in) :: op, d, a, b, c, k, line, col
        if (.not. allocated(prog%op)) then
            allocate (prog%op(256), prog%d(256), prog%a(256), prog%b(256), prog%c(256), &
                      prog%k(256), prog%line(256), prog%col(256))
        end if
        if (prog%nc == size(prog%op)) then
            call grow_int(prog%op); call grow_int(prog%d); call grow_int(prog%a)
            call grow_int(prog%b); call grow_int(prog%c); call grow_int(prog%k)
            call grow_int(prog%line); call grow_int(prog%col)
        end if
        prog%nc = prog%nc + 1
        pc = prog%nc
        prog%op(pc) = op
        if (k == 16) then
            ! (A REAL operation of kind 16: OP_QUAD of it.)
            select case (op)
            case (OP_RLT:OP_RNE, OP_RADD:OP_RATAN2, OP_RFUNC, OP_CVT_I_R, OP_CVT_R_R, OP_RMODEL, OP_RATAN2D, &
                  OP_RATAN2PI)
                prog%op(pc) = OP_QUAD
                prog%k(pc) = op
                prog%d(pc) = d
                prog%a(pc) = a
                prog%b(pc) = b
                prog%c(pc) = c
                prog%line(pc) = line
                prog%col(pc) = col
                return
            case (OP_ZADD:OP_ZFUNC)
                ! (A COMPLEX operation of kind 16: OP_CQUAD of it.)
                prog%op(pc) = OP_CQUAD
                prog%k(pc) = op
                prog%d(pc) = d
                prog%a(pc) = a
                prog%b(pc) = b
                prog%c(pc) = c
                prog%line(pc) = line
                prog%col(pc) = col
                return
            end select
        end if
        prog%d(pc) = d
        prog%a(pc) = a
        prog%b(pc) = b
        prog%c(pc) = c
        prog%k(pc) = k
        prog%line(pc) = line
        prog%col(pc) = col
    end function emit

    !> Replace instruction pc (emitted earlier as a placeholder).
    subroutine set_instr(pc, op, d, a, b, c, k)
        integer, intent(in) :: pc, op, d, a, b, c, k
        prog%op(pc) = op
        prog%d(pc) = d
        prog%a(pc) = a
        prog%b(pc) = b
        prog%c(pc) = c
        prog%k(pc) = k
    end subroutine set_instr

    !> Set the jump target of instruction pc to target.
    subroutine patch_target(pc, target)
        integer, intent(in) :: pc, target
        select case (prog%op(pc))
        case (OP_JMP, OP_CALL)
            prog%a(pc) = target
        case (OP_JMPF, OP_JMPT, OP_DO_TEST)
            prog%b(pc) = target
        case (OP_DO_NEXT, OP_ALOOP_NEXT)
            prog%d(pc) = target
        case (OP_ALOOP_INIT, OP_SKIP_UNDEF)
            prog%c(pc) = target
        end select
    end subroutine patch_target

    integer function new_frame() result(id)
        type(frame_t), allocatable :: tmp(:)
        if (.not. allocated(prog%frames)) allocate (prog%frames(4))
        if (prog%nframes == size(prog%frames)) then
            allocate (tmp(2*prog%nframes))
            tmp(1:prog%nframes) = prog%frames(1:prog%nframes)
            call move_alloc(tmp, prog%frames)
        end if
        prog%nframes = prog%nframes + 1
        id = prog%nframes
    end function new_frame

    subroutine add_optional(bank, store, pres)
        integer, intent(in) :: bank, store, pres
        integer, allocatable :: t1(:), t2(:), t3(:)
        if (.not. allocated(prog%opt_bank)) allocate (prog%opt_bank(8), prog%opt_store(8), prog%opt_pres(8))
        if (prog%nopt == size(prog%opt_bank)) then
            allocate (t1(2*prog%nopt), t2(2*prog%nopt), t3(2*prog%nopt))
            t1(1:prog%nopt) = prog%opt_bank(1:prog%nopt)
            t2(1:prog%nopt) = prog%opt_store(1:prog%nopt)
            t3(1:prog%nopt) = prog%opt_pres(1:prog%nopt)
            call move_alloc(t1, prog%opt_bank)
            call move_alloc(t2, prog%opt_store)
            call move_alloc(t3, prog%opt_pres)
        end if
        prog%nopt = prog%nopt + 1
        prog%opt_bank(prog%nopt) = bank
        prog%opt_store(prog%nopt) = store
        prog%opt_pres(prog%nopt) = pres
    end subroutine add_optional

    integer function new_format(fmt) result(id)
        type(format_t), intent(in) :: fmt
        type(format_t), allocatable :: tmp(:)
        if (.not. allocated(prog%formats)) allocate (prog%formats(8))
        if (prog%nfmt == size(prog%formats)) then
            allocate (tmp(2*size(prog%formats)))
            tmp(1:prog%nfmt) = prog%formats(1:prog%nfmt)
            call move_alloc(tmp, prog%formats)
        end if
        prog%nfmt = prog%nfmt + 1
        id = prog%nfmt
        prog%formats(id) = fmt
    end function new_format

    !> Register an array; the caller fills in the rest of its description.
    integer function new_array(name, rank) result(id)
        character(*), intent(in) :: name
        integer, intent(in) :: rank
        type(array_meta_t), allocatable :: tmp(:)
        if (.not. allocated(prog%arrays)) allocate (prog%arrays(16))
        if (prog%narr == size(prog%arrays)) then
            allocate (tmp(2*size(prog%arrays)))
            tmp(1:prog%narr) = prog%arrays(1:prog%narr)
            call move_alloc(tmp, prog%arrays)
        end if
        prog%narr = prog%narr + 1
        id = prog%narr
        prog%arrays(id)%name = name
        prog%arrays(id)%rank = rank
        prog%arrays(id)%is_temp = len(name) == 0
    end function new_array

    !> Allocate a slot in a bank. Constants pass defined = .true. with a value.
    !> Whether INTEGER or REAL slot s of the bank is a constant made by
    !> constant_int or constant_real (named CONST_SLOT_NAME).
    logical function const_slot(bank, s) result(yes)
        integer, intent(in) :: bank, s
        yes = .false.
        if (s <= 0) return
        select case (bank)
        case (BANK_INT)
            if (s <= prog%ni) yes = prog%idef(s) .and. prog%iname(s)%s == CONST_SLOT_NAME
        case (BANK_REAL)
            if (s <= prog%nr) yes = prog%rdef(s) .and. prog%rname(s)%s == CONST_SLOT_NAME
        end select
    end function const_slot

    !> A new slot of bank, with the initial value given. (The value may be an
    !> element of the table that grows here, prog%iinit(s): it is copied
    !> before the table grows.)
    integer function new_slot(bank, name, defined, ival, rval, lval, sval, zval) result(slot)
        integer, intent(in) :: bank
        character(*), intent(in) :: name
        logical, intent(in) :: defined
        integer(i8), intent(in), optional :: ival
        real(dp), intent(in), optional :: rval
        logical, intent(in), optional :: lval
        character(*), intent(in), optional :: sval
        complex(dp), intent(in), optional :: zval
        type(string_t), allocatable :: stmp(:)
        complex(dp), allocatable :: ztmp(:)
        integer(i8) :: iv
        real(dp) :: rv
        logical :: lv
        character(:), allocatable :: sv
        complex(dp) :: zv
        iv = 0
        rv = 0
        lv = .false.
        sv = ''
        zv = 0
        if (present(ival)) iv = ival
        if (present(rval)) rv = rval
        if (present(lval)) lv = lval
        if (present(sval)) sv = sval
        if (present(zval)) zv = zval
        select case (bank)
        case (BANK_COMPLEX)
            if (.not. allocated(prog%zinit)) allocate (prog%zinit(16))
            if (prog%nz == size(prog%zinit)) then
                allocate (ztmp(2*size(prog%zinit)))
                ztmp(1:prog%nz) = prog%zinit(1:prog%nz)
                call move_alloc(ztmp, prog%zinit)
            end if
            call reserve_meta(prog%nz, prog%zdef, prog%zname)
            prog%nz = prog%nz + 1
            slot = prog%nz
            prog%zinit(slot) = zv
            prog%zdef(slot) = defined
            prog%zname(slot)%s = name
        case (BANK_CHAR)
            if (.not. allocated(prog%cinit)) allocate (prog%cinit(64))
            if (prog%ncs == size(prog%cinit)) then
                allocate (stmp(2*size(prog%cinit)))
                stmp(1:prog%ncs) = prog%cinit(1:prog%ncs)
                call move_alloc(stmp, prog%cinit)
            end if
            call reserve_meta(prog%ncs, prog%cdef, prog%cname)
            prog%ncs = prog%ncs + 1
            slot = prog%ncs
            prog%cinit(slot)%s = sv
            prog%cdef(slot) = defined
            prog%cname(slot)%s = name
        case (BANK_INT)
            call reserve(prog%ni, prog%iinit, prog%idef, prog%iname)
            prog%ni = prog%ni + 1
            slot = prog%ni
            prog%iinit(slot) = iv
            prog%idef(slot) = defined
            prog%iname(slot)%s = name
        case (BANK_REAL)
            if (.not. allocated(prog%rinit)) allocate (prog%rinit(64))
            if (prog%nr == size(prog%rinit)) call grow_real(prog%rinit)
            call reserve_meta(prog%nr, prog%rdef, prog%rname)
            prog%nr = prog%nr + 1
            slot = prog%nr
            prog%rinit(slot) = rv
            prog%rdef(slot) = defined
            prog%rname(slot)%s = name
        case default
            if (.not. allocated(prog%linit)) allocate (prog%linit(64))
            if (prog%nl == size(prog%linit)) call grow_logical(prog%linit)
            call reserve_meta(prog%nl, prog%ldef, prog%lname)
            prog%nl = prog%nl + 1
            slot = prog%nl
            prog%linit(slot) = lv
            prog%ldef(slot) = defined
            prog%lname(slot)%s = name
        end select
    end function new_slot

    integer function new_string(s) result(id)
        character(*), intent(in) :: s
        type(string_t), allocatable :: tmp(:)
        if (.not. allocated(prog%strings)) allocate (prog%strings(16))
        if (prog%ns == size(prog%strings)) then
            allocate (tmp(2*size(prog%strings)))
            tmp(1:prog%ns) = prog%strings(1:prog%ns)
            call move_alloc(tmp, prog%strings)
        end if
        prog%ns = prog%ns + 1
        id = prog%ns
        prog%strings(id)%s = s
    end function new_string

    subroutine reserve(n, init, def, names)
        integer, intent(in) :: n
        integer(i8), allocatable, intent(inout) :: init(:)
        logical, allocatable, intent(inout) :: def(:)
        type(string_t), allocatable, intent(inout) :: names(:)
        integer(i8), allocatable :: tmp(:)
        if (.not. allocated(init)) allocate (init(64))
        if (n == size(init)) then
            allocate (tmp(2*size(init)))
            tmp(1:n) = init(1:n)
            call move_alloc(tmp, init)
        end if
        call reserve_meta(n, def, names)
    end subroutine reserve

    subroutine reserve_meta(n, def, names)
        integer, intent(in) :: n
        logical, allocatable, intent(inout) :: def(:)
        type(string_t), allocatable, intent(inout) :: names(:)
        logical, allocatable :: ltmp(:)
        type(string_t), allocatable :: stmp(:)
        if (.not. allocated(def)) allocate (def(64), names(64))
        if (n == size(def)) then
            allocate (ltmp(2*size(def)), stmp(2*size(def)))
            ltmp(1:n) = def(1:n)
            stmp(1:n) = names(1:n)
            call move_alloc(ltmp, def)
            call move_alloc(stmp, names)
        end if
    end subroutine reserve_meta

    subroutine grow_int(a)
        integer, allocatable, intent(inout) :: a(:)
        integer, allocatable :: tmp(:)
        allocate (tmp(2*size(a)))
        tmp(1:size(a)) = a
        call move_alloc(tmp, a)
    end subroutine grow_int

    subroutine grow_real(a)
        real(dp), allocatable, intent(inout) :: a(:)
        real(dp), allocatable :: tmp(:)
        allocate (tmp(2*size(a)))
        tmp(1:size(a)) = a
        call move_alloc(tmp, a)
    end subroutine grow_real

    subroutine grow_logical(a)
        logical, allocatable, intent(inout) :: a(:)
        logical, allocatable :: tmp(:)
        allocate (tmp(2*size(a)))
        tmp(1:size(a)) = a
        call move_alloc(tmp, a)
    end subroutine grow_logical

    !> Whether -finit-... gives a value to variables of bank.
    logical function finit_bank(bank) result(yes)
        integer, intent(in) :: bank
        select case (bank)
        case (BANK_INT); yes = finit_int
        case (BANK_REAL, BANK_COMPLEX); yes = finit_real
        case (BANK_LOGICAL); yes = finit_log
        case (BANK_CHAR); yes = finit_char
        case default; yes = .false.
        end select
    end function finit_bank

    !> Static scalar slot of bank given its -finit-... value at the start of
    !> the run (a local of the main program, or SAVE).
    subroutine finit_static(bank, slot)
        integer, intent(in) :: bank, slot
        if (.not. finit_bank(bank)) return
        select case (bank)
        case (BANK_INT); prog%iinit(slot) = finit_ival; prog%idef(slot) = .true.
        case (BANK_REAL); prog%rinit(slot) = finit_rval; prog%rdef(slot) = .true.
        case (BANK_COMPLEX); prog%zinit(slot) = cmplx(finit_rval, finit_rval, kind=dp); prog%zdef(slot) = .true.
        case (BANK_LOGICAL); prog%linit(slot) = finit_lval; prog%ldef(slot) = .true.
        case (BANK_CHAR)
            prog%cinit(slot)%s = repeat(achar(finit_cval), len(prog%cinit(slot)%s))
            prog%cdef(slot) = .true.
        end select
    end subroutine finit_static

end module sf_bytecode
