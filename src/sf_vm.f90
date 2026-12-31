! SPDX-License-Identifier: MIT
!> Bytecode interpreter.
!>
!> INTEGER arithmetic is checked: overflow, division by zero and conversions out
!> of range are runtime errors. REAL arithmetic follows IEEE rules, as compiled
!> code does. REAL(4) results are rounded to REAL(4) after each operation; for
!> + - * / and sqrt, rounding the REAL(8) result gives the correctly rounded
!> REAL(4) result. Reading a variable that has not been defined is an error.
!>
!> Arrays live in a table indexed by array number. Elements are addressed by
!> a 0-based linear index in array element order (column major). Every
!> variable array tracks which elements are defined; temporaries are always
!> completely written before they are read, so they do not.
!>
!> Array storage is held by pointer so that a dummy argument can share the
!> storage of its actual argument (owner = .false.); functions are pure and
!> arguments INTENT(IN), so the actual cannot change during the call.
module sf_vm
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit, int8, int16, int32, int64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_value, ieee_positive_inf, ieee_negative_inf
    use, intrinsic :: iso_fortran_env, only: real128
    use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_null_ptr, c_associated, c_int64_t, c_intptr_t, c_f_pointer, &
                                           c_double, c_int
    use sf_base
    use sf_bytecode
    use sf_listfmt
    use sf_native, only: native_call
    use sf_pi_math
    use sf_format, only: format_t, parse_format, fmt_begin, fmt_int, fmt_real, fmt_real16, fmt_logical, fmt_string, &
                         fmt_end, fmt_error, fmt_record, fmt_lens, fmt_nrec, fmt_push, fmt_pop, in_begin, in_end, in_eof, &
                         fmt_in_begin, fmt_in_end, fmt_in_field, ld_begin, ld_next, LD_VALUE, LD_NULL, LD_STOP, LD_EOF, &
                         put_out, out_ios, out_msg, in_ios, in_msg, in_noadv, in_eor, in_size, in_keep, &
                         fmt_set_modes, ld_set_comma, in_pad_no, nml_find_group, nml_designator, nml_value_ahead, &
                         in_forget
    implicit none
    private
    public :: vm_run, ib, rb, lb, cb, zb, arrs, arr_t, program_name, program_args, wrap_ints
    !> `-fwrapv`: INTEGER overflow wraps around (two's complement) rather than
    !> being an error.
    logical :: wrap_ints = .false.
    integer, parameter :: i16 = selected_int_kind(30)
    public :: repl_names, repl_isarr, repl_bank, repl_id, repl_kind, repl_restore_file, repl_save, repl_show, repl_value_text

    type :: arr_t
        integer :: bank = 0, kind = 0, rank = 0
        logical :: alloc = .false., tracked = .false., owner = .true.
        !> A heap leaf of deferred-length CHARACTER: it tracks undefined
        !> (unallocated) elements, its flags kept (with the capacity of its
        !> values) even when all are defined, so that allocating an object
        !> costs O(1).
        logical :: heap_def = .false.
        integer(i8) :: lo(MAX_RANK) = 1, ext(MAX_RANK) = 0, mult(MAX_RANK) = 0
        integer(i8) :: n = 0, ndef = 0
        integer(i8), pointer, contiguous :: iv(:) => null()
        real(dp), pointer, contiguous :: rv(:) => null()
        logical, pointer, contiguous :: lv(:) => null()
        type(string_t), pointer, contiguous :: sv(:) => null()
        complex(dp), pointer, contiguous :: zv(:) => null()
        !> `CHARACTER`: the length of every element, or -1 when each keeps its own.
        integer :: clen = -1
        !> `CHARACTER` with clen -1 and no elements: the element length that
        !> LEN gives (that of the zero-size value last assigned).
        integer :: zlen = 0
        !> def(i) for element i while some element is undefined (ndef < n).
        logical, pointer, contiguous :: def(:) => null()
        !> A box: how often it was written back. A window: the box it is bound
        !> to and that count when it was bound.
        integer :: ver = 0, box = 0
        !> A copy of a section bound to an assumed-shape dummy: the section's
        !> memory strides in its array, for IS_CONTIGUOUS (otherwise mult).
        logical :: strided = .false.
        integer(i8) :: mstride(MAX_RANK) = 0
        !> Handles to objects of this derived type, for a CLASS(*) array.
        integer :: dyn_dt = 0
    end type arr_t

    type(arr_t), allocatable, target :: arrs(:)

    !> Views (OP_VIEW): pointers to structures that are not objects of a
    !> heap. A view's handle is -(its number); an access to a heap column
    !> with it goes to the view's pointer for that column (view_elem).
    type :: view_t
        integer :: dt = 0
        type(arr_t), allocatable :: d(:)
    end type view_t
    type(view_t), allocatable :: views(:)
    integer :: nviews = 0
    !> Views by the address of their first component, to reuse one for the
    !> same target (open addressing; 0 is empty).
    integer, allocatable :: view_hash(:)
    !> Whether each array is a heap column (which a view may stand for).
    logical, allocatable :: heap_col(:)
    !> The dynamic type of a view, as its type column gives it.
    integer(i8), target :: view_tid(1) = 0

    ! Boxes: the storage of the ALLOCATABLE array components of the elements
    ! of arrays of structures, by number (free ones are reused).
    type(arr_t), allocatable, target :: boxes(:)
    integer, allocatable :: box_free(:)
    integer :: nbox = 0, nbox_free = 0

    !> The banks are targets: a scalar pointer refers to a slot.
    integer(i8), allocatable, target :: ib(:)
    real(dp), allocatable, target :: rb(:)
    logical, allocatable, target :: lb(:)
    type(string_t), allocatable, target :: cb(:)
    complex(dp), allocatable, target :: zb(:)
    logical, allocatable :: idf(:), rdf(:), ldf(:), cdf(:), zdf(:)

    !> The command line of the program: its name (argument 0) and the
    !> arguments given to sfort after "--".
    character(:), allocatable :: program_name
    type(string_t), allocatable :: program_args(:)

    !> The results of the last EXECUTE_COMMAND_LINE.
    integer :: exec_exit = 0, exec_cmdstat = 0
    character(512) :: exec_msg = ''

    !> The clock read by the last DATE_AND_TIME, for its arguments.
    character(10) :: dt_date = '', dt_time = '', dt_zone = ''
    integer :: dt_values(8) = 0
    !> The state of gfortran's extension generator IRAND and RAND (as
    !> libgfortran's 64-bit unsigned one, only ever negative just after a
    !> negative seed).
    integer(i8) :: gnu_rand_seed = 1
    !> The parts S_GNU_CLOCK computed (see sf_bytecode), and the CPU times of
    !> the last DTIME.
    real(dp) :: gnu_rparts(2) = 0, gnu_dtime_last(2) = 0
    integer :: gnu_iparts(9) = 0

    !> The clock and calendar, from sf_dl.c.
    interface
        subroutine c_cpu_times(user, sys) bind(c, name='sf_cpu_times')
            import :: c_double
            real(c_double), intent(out) :: user, sys
        end subroutine c_cpu_times
        integer(c_int64_t) function c_time_now() bind(c, name='sf_time_now')
            import :: c_int64_t
        end function c_time_now
        integer(c_int) function c_time_parts(t, local, v) bind(c, name='sf_time_parts')
            import :: c_int, c_int64_t
            integer(c_int64_t), value :: t
            integer(c_int), value :: local
            integer(c_int), intent(out) :: v(9)
        end function c_time_parts
        subroutine c_sleep_ms(ms) bind(c, name='sf_sleep_ms')
            import :: c_int
            integer(c_int), value :: ms
        end subroutine c_sleep_ms
        subroutine c_abort() bind(c, name='sf_abort')
        end subroutine c_abort
    end interface
    integer(i8), parameter :: MIN4 = -2147483648_i8, MAX4 = 2147483647_i8
    integer(i8), parameter :: MAX8 = huge(1_i8), MIN8 = -huge(1_i8) - 1_i8

    !> In constant mode (compile-time evaluation), errors are source errors.
    logical :: constant_mode = .false.
    integer :: pc

    !> Output record being built.
    character(:), allocatable :: rec
    integer :: rlen = 0
    logical :: first_item, prev_string
    !> The output statement being executed uses a format (not list-directed).
    logical :: formatted = .false.
    !> An output statement is in progress (output is not recursive).
    logical :: printing = .false.
    !> Destination of the output statement: a unit (6 or 0), or, for an
    !> internal WRITE, capture of the record into a CHARACTER slot.
    integer :: out_unit = 6, wr_iostat = 0
    logical :: out_advance = .true.
    logical :: capture = .false.
    ! A format given at run time by a CHARACTER value.
    type(format_t), target :: run_format

    !> Output statements interrupted by an internal WRITE in a function.
    type :: print_state_t
        character(:), allocatable :: rec, ubuf
        integer :: rlen = 0, out_unit = 6, wr_iostat = 0, wr_iomsg = 0
        integer(i8) :: ulen = 0
        logical :: out_advance = .true.
        logical :: first_item = .true., prev_string = .false., formatted = .false., capture = .false.
        logical :: unformatted = .false.
        !> The run-time format of the statement, which the inner one may replace.
        type(format_t) :: run_format
    end type print_state_t
    type(print_state_t) :: print_stack(16)
    integer :: nprint = 0

    !> The READ statement being executed: formatted or list-directed, the
    !> IOSTAT= slot (0 if none), the status so far, and the item number.
    !> An unformatted WRITE: the bytes of its items so far (ulen of ubuf).
    logical :: unformatted = .false.
    character(:), allocatable :: ubuf
    integer(i8) :: ulen = 0
    !> An unformatted READ: from a stream (item by item), or from the record
    !> rd_rec of a sequential file, of which rd_rpos bytes are used.
    logical :: rd_unf = .false., rd_stream = .false.
    character(:), allocatable :: rd_rec
    integer(i8) :: rd_rpos = 0
    !> Units of sequential unformatted files: opened as streams, with the
    !> records and their length markers written and read by sfort, as
    !> gfortran lays them out (a 4-byte length before and after each record).
    integer, allocatable :: seq_units(:)

    logical :: reading = .false., rd_formatted = .false., rd_failed = .false.
    integer :: rd_iostat = 0, rd_code = 0, rd_item = 0, rd_unit = 5
    logical :: rd_nested = .false.
    !> Set by OP_READ_OPTS for the next READ: ADVANCE='NO' and the SIZE= slot.
    logical :: rd_noadv = .false., rd_eor = .false.
    integer :: rd_size = 0, rd_iomsg = 0, wr_iomsg = 0, next_wr_iomsg = 0
    !> An ADVANCE= given by an expression: the slot of its value, for the next
    !> output statement.
    integer :: next_wr_advance = 0
    !> Connection modes (F2003): DECIMAL=, SIGN=, ROUND=, DELIM=, PAD=,
    !> BLANK=, LEADING_ZERO=, in upper case: those of the next READ or WRITE
    !> statement ('' when not given), and those of each unit OPEN gave them.
    character(len=20) :: pend_mode(IO_MODE1:IO_MODE2) = ''
    !> POS= of the next READ or WRITE (0: none).
    integer(i8) :: pend_pos = 0
    type :: umode_t
        integer :: unit = 0
        character(len=20) :: m(IO_MODE1:IO_MODE2) = ''
    end type umode_t
    type(umode_t), allocatable :: umodes(:)
    integer :: numodes = 0
    !> DELIM= of the list-directed output statement in progress, and of a
    !> namelist one (QUOTE unless given); whether its DECIMAL= is COMMA.
    character(len=20) :: cur_delim = 'NONE', nml_delim = 'QUOTE'
    logical :: cur_comma = .false.
    !> The objects of the namelist group of the next READ or WRITE (see
    !> OP_NML_ITEM).
    type :: nml_ent_t
        character(:), allocatable :: name
        integer :: store = 0, flags = 0, bank = 0, kind = 0
    end type nml_ent_t
    type(nml_ent_t), allocatable :: nml_ents(:)
    integer :: nnml = 0
    !> The options of the next OP_LOC_DIM (see OP_LOC_OPTS).
    integer :: loc_mask = 0, loc_value = 0, loc_mask_scalar = 0
    logical :: loc_back = .false.
    !> The array SHIFT and BOUNDARY of the next CSHIFT or EOSHIFT, or 0.
    integer :: shift_arr = 0, bound_arr = 0
    character(:), allocatable :: rd_gmsg, rd_msg
    integer, parameter :: IOSTAT_BAD_VALUE = 5010

    !> Return addresses of active function calls. Functions are not recursive,
    !> so the depth is at most the number of functions.
    integer, allocatable :: call_stack(:)
    integer :: csp = 0

    !> Freed objects of each hierarchy of types (by root type), to be reused.
    type :: free_t
        integer(i8), allocatable :: h(:)
        integer :: n = 0
    end type free_t
    type(free_t), allocatable :: free_lists(:)

    !> Saved frames of recursive procedures, and how many activations of each
    !> frame are in progress.
    type :: saved_frame_t
        logical :: saved = .false.
        integer(i8), allocatable :: iv(:)
        real(dp), allocatable :: rv(:)
        logical, allocatable :: lv(:), idf(:), rdf(:), ldf(:), cdf(:)
        type(string_t), allocatable :: cv(:)
        complex(dp), allocatable :: zv(:)
        logical, allocatable :: zdf(:)
        type(arr_t), allocatable :: av(:)
    end type saved_frame_t
    type(saved_frame_t), allocatable :: fstack(:)
    integer :: nfs = 0
    integer, allocatable :: fdepth(:)

    !> Specifiers given by OP_IOSPEC for the next OP_IOCTL: slots (0 = absent),
    !> and for IOMSG= and NAME= whether the variable has deferred length.
    integer :: io_slot(IO_NSPEC) = 0, io_flag(IO_NSPEC) = 0

    ! The REPL: the storage kept from one step to the next (names, whether an
    ! array, bank, slot or array number), and the file to restore it from
    ! when the program starts.
    type(string_t), allocatable :: repl_names(:)
    logical, allocatable :: repl_isarr(:)
    integer, allocatable :: repl_bank(:), repl_id(:), repl_kind(:)
    character(:), allocatable :: repl_restore_file

    !> Bounds given by OP_ADIM for the next OP_ALLOC.
    integer(i8) :: pend_lo(MAX_RANK), pend_hi(MAX_RANK)
    !> The type codes of the objects whose addresses C_LOC gave (a table
    !> hashed by address, newer entries replacing older ones), so that
    !> C_F_POINTER can reject a pointer of another type or kind.
    integer, parameter :: NCLOC = 4096
    integer(i8) :: cloc_addr(0:NCLOC - 1) = 0
    integer :: cloc_code(0:NCLOC - 1) = 0

    !> Section being described by OP_SEC_BEGIN and the per-dimension ops.
    !> sec_kind: 1 = scalar subscript, 2 = triplet, 3 = vector subscript.
    integer :: sec_arr = 0
    integer :: sec_kind(MAX_RANK), sec_vec(MAX_RANK)
    integer(i8) :: sec_first(MAX_RANK), sec_step(MAX_RANK), sec_cnt(MAX_RANK)

    !> Vector loops: an element loop (OP_ALOOP_INIT ... OP_ALOOP_NEXT) whose body
    !> is REAL arithmetic on the elements is run a block of elements at a time,
    !> each operation over the whole block, when every array it reads is
    !> completely defined. The operations and their order of rounding are those
    !> of the bytecode, so the results are the same. vplan_of(pc) is the plan
    !> of the loop starting at pc: 0 not yet made, -1 none.
    integer, parameter :: VCH = 512, VEC_MIN = 16
    integer, parameter :: V_LOAD = 1, V_STORE = 2, V_BIN = 3, V_POWI = 4, V_UN = 5, V_CVTI = 6, V_RAND = 7, &
                          V_ACC = 8, V_MINMAX = 9, V_MOV = 10
    !> An operation: what (V_*), the opcode, kind and field c of the bytecode,
    !> and its operands: columns of the work block, or an array (V_LOAD,
    !> V_STORE), an INTEGER slot (b of V_POWI, a of V_CVTI) or a REAL slot
    !> (the accumulator d of V_ACC and V_MINMAX).
    type :: vins_t
        integer :: what = 0, op = 0, k = 0, c = 0, d = 0, a = 0, b = 0
    end type vins_t
    type :: vplan_t
        type(vins_t), allocatable :: ins(:)
        !> The REAL slot of each column; whether it is an input (read, never
        !> written, so the same for every element).
        integer, allocatable :: col_slot(:)
        logical, allocatable :: col_in(:)
        !> INTEGER slots read, accumulators and LOGICAL temporaries.
        integer, allocatable :: ints(:), accs(:), logs(:)
    end type vplan_t
    integer, allocatable :: vplan_of(:)
    type(vplan_t), allocatable :: vplans(:)
    integer :: nvplans = 0
    real(dp), allocatable :: vwork(:, :)

    !> The address passed for a zero-size array argument of a native procedure.
    real(dp), target :: empty_target(1) = 0

contains

    !> Run the program from instruction start: the dispatch loop. The slot
    !> banks are set from their initial values, the instructions are packed
    !> into an array, and each is decoded into op, d, a, b, c, k and executed by
    !> the select below; groups of related ops go to their own routines
    !> (array_op, char_op, print_op, read_op, ...). With const_eval, it
    !> evaluates a constant expression for the compiler instead (an error is
    !> reported as the compiler's).
    subroutine vm_run(start, const_eval)
        integer, intent(in) :: start
        logical, intent(in) :: const_eval
        integer(i8) :: x, y, r
        real(dp) :: u, w
        integer :: op, d, a, b, c, k
        integer, allocatable :: code(:, :)
        logical :: ok

        constant_mode = const_eval
        if (allocated(ib)) deallocate (ib, idf)
        if (allocated(rb)) deallocate (rb, rdf)
        if (allocated(lb)) deallocate (lb, ldf)
        if (prog%ni > 0) then
            ib = prog%iinit(1:prog%ni); idf = prog%idef(1:prog%ni)
        else
            allocate (ib(0), idf(0))
        end if
        if (prog%nr > 0) then
            rb = prog%rinit(1:prog%nr); rdf = prog%rdef(1:prog%nr)
        else
            allocate (rb(0), rdf(0))
        end if
        if (prog%nl > 0) then
            lb = prog%linit(1:prog%nl); ldf = prog%ldef(1:prog%nl)
        else
            allocate (lb(0), ldf(0))
        end if
        if (allocated(cb)) deallocate (cb, cdf)
        if (prog%ncs > 0) then
            cb = prog%cinit(1:prog%ncs); cdf = prog%cdef(1:prog%ncs)
        else
            allocate (cb(0), cdf(0))
        end if
        if (allocated(zb)) deallocate (zb, zdf)
        if (prog%nz > 0) then
            zb = prog%zinit(1:prog%nz); zdf = prog%zdef(1:prog%nz)
        else
            allocate (zb(0), zdf(0))
        end if

        call init_arrays(const_eval)
        if (allocated(vplan_of)) deallocate (vplan_of)
        allocate (vplan_of(prog%nc))
        vplan_of = 0
        if (.not. const_eval .and. allocated(repl_restore_file)) call repl_restore(repl_restore_file)
        if (.not. allocated(call_stack)) allocate (call_stack(256))
        csp = 0
        if (allocated(fdepth)) deallocate (fdepth)
        allocate (fdepth(max(prog%nframes, 1)))
        fdepth = 0
        if (.not. allocated(fstack)) allocate (fstack(64))
        nfs = 0
        if (allocated(free_lists)) deallocate (free_lists)
        printing = .false.
        reading = .false.
        nprint = 0
        rlen = 0
        if (.not. allocated(rec)) allocate (character(256) :: rec)
        first_item = .true.
        prev_string = .false.
        ! The instructions, packed for the dispatch loop.
        allocate (code(0:5, prog%nc))
        code(0, :) = prog%op(1:prog%nc)
        code(1, :) = prog%d(1:prog%nc)
        code(2, :) = prog%a(1:prog%nc)
        code(3, :) = prog%b(1:prog%nc)
        code(4, :) = prog%c(1:prog%nc)
        code(5, :) = prog%k(1:prog%nc)
        pc = start - 1
        do
            pc = pc + 1
            op = code(0, pc)
            d = code(1, pc); a = code(2, pc); b = code(3, pc); c = code(4, pc); k = code(5, pc)
            select case (op)
            case (OP_HALT)
                return
            case (OP_NOP)
                continue
            case (OP_JMP)
                pc = a - 1
            case (OP_JMPF)
                if (.not. getl(a)) pc = b - 1
            case (OP_JMPT)
                if (getl(a)) pc = b - 1
            case (OP_SKIP_UNDEF)
                ! a = slot, b = its bank, c = target: if a is not defined, slot
                ! d (when d > 0) of bank k becomes not defined and execution
                ! goes to c
                select case (b)
                case (BANK_INT); ok = idf(a)
                case (BANK_REAL); ok = rdf(a)
                case (BANK_COMPLEX); ok = zdf(a)
                case (BANK_CHAR); ok = cdf(a)
                case default; ok = ldf(a)
                end select
                if (.not. ok) then
                    if (d > 0) then
                        select case (k)
                        case (BANK_INT); idf(d) = .false.
                        case (BANK_REAL); rdf(d) = .false.
                        case (BANK_COMPLEX); zdf(d) = .false.
                        case (BANK_CHAR); cdf(d) = .false.
                        case default; ldf(d) = .false.
                        end select
                    end if
                    pc = c - 1
                end if
            case (OP_MOVI)
                ib(d) = geti(a); idf(d) = .true.
            case (OP_MOVR)
                rb(d) = getr(a); rdf(d) = .true.
            case (OP_MOVL)
                lb(d) = getl(a); ldf(d) = .true.
            case (OP_MOVX)
                ! d = destination, a = source, b = bank: copy the value and
                ! whether it is defined (for INTENT(INOUT) and OUT arguments)
                select case (b)
                case (BANK_INT); ib(d) = ib(a); idf(d) = idf(a)
                case (BANK_REAL); rb(d) = rb(a); rdf(d) = rdf(a)
                case (BANK_COMPLEX); zb(d) = zb(a); zdf(d) = zdf(a)
                case (BANK_CHAR); cb(d)%s = cb(a)%s; cdf(d) = cdf(a)
                case default; lb(d) = lb(a); ldf(d) = ldf(a)
                end select

            ! ---------------------------------------------------- INTEGER
            case (OP_IADD)
                x = geti(a); y = geti(b)
                if (k < 8) then
                    r = x + y
                    if (r > int_max(k) .or. r < int_min(k)) r = wrapped(int(r, kind=i16), k)
                else
                    if ((y > 0 .and. x > MAX8 - y) .or. (y < 0 .and. x < MIN8 - y)) then
                        r = wrapped(int(x, kind=i16) + y, 8)
                    else
                        r = x + y
                    end if
                end if
                call seti(d, r)
            case (OP_ISUB)
                x = geti(a); y = geti(b)
                if (k < 8) then
                    r = x - y
                    if (r > int_max(k) .or. r < int_min(k)) r = wrapped(int(r, kind=i16), k)
                else
                    if ((y < 0 .and. x > MAX8 + y) .or. (y > 0 .and. x < MIN8 + y)) then
                        r = wrapped(int(x, kind=i16) - y, 8)
                    else
                        r = x - y
                    end if
                end if
                call seti(d, r)
            case (OP_IMUL)
                call seti(d, checked_mul(geti(a), geti(b), k))
            case (OP_IDIV)
                x = geti(a); y = geti(b)
                if (y == 0) call fail('integer division by zero')
                if (y == -1) then
                    call seti(d, negate(x, k))
                else
                    call seti(d, x/y)
                end if
            case (OP_IPOW)
                call seti(d, int_power(geti(a), geti(b), k))
            case (OP_INEG)
                call seti(d, negate(geti(a), k))
            case (OP_IABS)
                x = geti(a)
                if (x < 0) x = negate(x, k)
                call seti(d, x)
            case (OP_IMOD, OP_IMODULO)
                ! d = MOD(a, b) or MODULO(a, b) (a, b, d INTEGER slots)
                x = geti(a); y = geti(b)
                if (y == 0) then
                    if (op == OP_IMOD) call fail('MOD with a zero second argument')
                    call fail('MODULO with a zero second argument')
                end if
                if (y == -1) then
                    r = 0
                else if (op == OP_IMOD) then
                    r = mod(x, y)
                else
                    r = modulo(x, y)
                end if
                call seti(d, r)
            case (OP_IMIN)
                call seti(d, min(geti(a), geti(b)))
            case (OP_IMAX)
                call seti(d, max(geti(a), geti(b)))
            case (OP_ISIGN)
                x = geti(a); y = geti(b)
                if (x < 0) x = negate(x, k)
                if (y < 0) x = -x
                call seti(d, x)
            case (OP_ILT); call setl(d, geti(a) < geti(b))
            case (OP_ILE); call setl(d, geti(a) <= geti(b))
            case (OP_IGT); call setl(d, geti(a) > geti(b))
            case (OP_IGE); call setl(d, geti(a) >= geti(b))
            case (OP_IEQ); call setl(d, geti(a) == geti(b))
            case (OP_INE); call setl(d, geti(a) /= geti(b))

            ! ---------------------------------------------------- REAL
            case (OP_RLT); call setl(d, getr(a) < getr(b))
            case (OP_RLE); call setl(d, getr(a) <= getr(b))
            case (OP_RGT); call setl(d, getr(a) > getr(b))
            case (OP_RGE); call setl(d, getr(a) >= getr(b))
            case (OP_REQ); call setl(d, getr(a) == getr(b))
            case (OP_RNE); call setl(d, getr(a) /= getr(b))
            case (OP_RADD); call setr(d, getr(a) + getr(b), k)
            case (OP_RSUB); call setr(d, getr(a) - getr(b), k)
            case (OP_RMUL); call setr(d, getr(a)*getr(b), k)
            case (OP_RDIV); call setr(d, getr(a)/getr(b), k)
            case (OP_RPOW)
                u = getr(a); w = getr(b)
                if (k == 4) then
                    call setr(d, real(real(u, kind=sp)**real(w, kind=sp), kind=dp), 4)
                else
                    call setr(d, u**w, 8)
                end if
            case (OP_RPOWI)
                ! c = kind of the INTEGER exponent
                u = getr(a); x = geti(b)
                if (k == 4) then
                    if (c == 4) then
                        call setr(d, real(real(u, kind=sp)**int(x, kind=i4), kind=dp), 4)
                    else
                        call setr(d, real(real(u, kind=sp)**x, kind=dp), 4)
                    end if
                else
                    if (c == 4) then
                        call setr(d, u**int(x, kind=i4), 8)
                    else
                        call setr(d, u**x, 8)
                    end if
                end if
            case (OP_RNEG); call setr(d, -getr(a), k)
            case (OP_RABS); call setr(d, abs(getr(a)), k)
            case (OP_RMIN)
                u = getr(a); w = getr(b)
                call setr(d, merge(w, u, w < u .or. ieee_is_nan(u)), k)
            case (OP_RMAX)
                u = getr(a); w = getr(b)
                call setr(d, merge(w, u, w > u .or. ieee_is_nan(u)), k)
            case (OP_RSIGN); call setr(d, sign(getr(a), getr(b)), k)
            case (OP_RMOD, OP_RMODULO, OP_RATAN2, OP_RATAN2D, OP_RATAN2PI)
                ! d = f(a, b) of REAL kind k: MOD, MODULO, ATAN2, ATAN2D, ATAN2PI (c: options
                ! of real_binary4/8)
                u = getr(a); w = getr(b)
                if (k == 4) then
                    call setr(d, real(real_binary4(op, real(u, kind=sp), real(w, kind=sp), c), kind=dp), 4)
                else
                    call setr(d, real_binary8(op, u, w, c), 8)
                end if
            case (OP_RFUNC)
                ! d = f(a) of REAL kind k, f the F_ code c (SQRT, EXP, SIN, ...)
                u = getr(a)
                if (k == 4) then
                    call setr(d, real(real_func4(c, real(u, kind=sp)), kind=dp), 4)
                else
                    call setr(d, real_func8(c, u), 8)
                end if
            case (OP_IBIT)
                ! d = bit function c (a BI_ code) of a and b, of INTEGER kind k: a
                ! LOGICAL for BTEST and the comparisons (c >= BI_BTEST), else an INTEGER
                if (c >= BI_BTEST) then
                    call setl(d, bit_test(c, geti(a), geti(b), k))
                else if (c == BI_NOT .or. c == BI_POPCNT .or. c == BI_POPPAR .or. c == BI_LEADZ .or. &
                         c == BI_TRAILZ .or. c == BI_MASKL .or. c == BI_MASKR) then
                    call seti(d, bit_op(c, geti(a), 0_i8, k))
                else
                    call seti(d, bit_op(c, geti(a), geti(b), k))
                end if
            case (OP_IBITS)
                ! d = IBITS(a, b, c) of INTEGER kind k
                call seti(d, bits_of(geti(a), geti(b), geti(c), k))
            case (OP_ISHFTC)
                ! d = ISHFTC(a, b, c) of INTEGER kind k (c: slot of SIZE)
                call seti(d, circular_shift(geti(a), geti(b), geti(c), k))
            case (OP_BOX_BIND)
                ! Window d onto the box of element ib(b) + 1 of array a (box numbers)
                call box_bind(d, a, ib(b) + 1)
            case (OP_BOX_UNBIND)
                ! Window d back into the box of element ib(b) + 1 of array a
                call box_unbind(d, a, ib(b) + 1)
            case (OP_BOX_COPY)
                ! Array of boxes d = a deep copy of the boxes of array a. Arrays
                ! of CLASS(*) values: k = 1, d = a with each value's object
                ! copied; k = 2, each object of d (= a) replaced by a copy;
                ! k = 3, each object of a freed
                select case (k)
                case (1)
                    call any_array_copy(d, a)
                case (2)
                    call any_array_each(d, .true.)
                case (3)
                    call any_array_each(a, .false.)
                case default
                    call box_copy(d, a)
                end select
            case (OP_BOX_CLEAR)
                ! Release every box of array a
                call box_clear(a)
            case (OP_RANK)
                ! d = the rank of array a (an assumed-rank dummy's is its actual's)
                call seti(d, int(arrs(a)%rank, kind=i8))
            case (OP_TRANSFER)
                call transfer_op(d, a, b, c, k)
            case (OP_TOKENIZE)
                ! TOKENIZE of string a by set b into array d; c: which form and result
                call tokenize_op(d, getc(a), getc(b), c)
            case (OP_QUAD)
                ! A REAL(16) operation (see sf_bytecode): k = the operation
                call quad_op(k, d, a, b, c)
            case (OP_CQUAD)
                ! A COMPLEX(16) operation (see sf_bytecode): k = the operation
                call cquad_op(k, d, a, b, c)
            case (OP_RMODEL)
                ! Numeric model function c (an MD_ code) of REAL kind k: d = f(a), or
                ! f(a, b) with b INTEGER (SCALE, SET_EXPONENT) or REAL (NEAREST, DIM,
                ! HYPOT); BESSEL_JN/YN(a, b) with order a
                select case (c)
                case (MD_EXPONENT)
                    call seti(d, model_exponent(getr(a), k))
                case (MD_SCALE, MD_SET_EXPONENT)
                    call setr(d, model_op(c, getr(a), 0.0_dp, geti(b), k), k)
                case (MD_BESSEL_JN, MD_BESSEL_YN)
                    call setr(d, model_op(c, getr(b), 0.0_dp, geti(a), k), k)
                case (MD_NEAREST, MD_DIM, MD_HYPOT)
                    call setr(d, model_op(c, getr(a), getr(b), 0_i8, k), k)
                case default
                    call setr(d, model_op(c, getr(a), 0.0_dp, 0_i8, k), k)
                end select

            ! ---------------------------------------------------- conversions
            case (OP_CVT_I_I)
                x = geti(a)
                if (k < 8 .and. (x > int_max(k) .or. x < int_min(k))) then
                    ! (With -fwrapv, its low-order bits, as gfortran keeps.)
                    if (.not. wrap_ints) &
                        call fail('INTEGER value '//int_str(x)//' does not fit in INTEGER('//int_str(int(k, kind=i8))//')')
                    x = wrapped(int(x, kind=i16), k)
                end if
                call seti(d, x)
            case (OP_CVT_I_R)
                ! d = REAL(a, k) of INTEGER a
                x = geti(a)
                if (k == 4) then
                    call setr(d, real(real(x, kind=sp), kind=dp), 4)
                else
                    call setr(d, real(x, kind=dp), 8)
                end if
            case (OP_CVT_R_R)
                ! d = REAL(a, k) of REAL a (rounded to kind 4 when k = 4)
                call setr(d, getr(a), k)
            case (OP_CVT_R_I)
                ! d = INT(a, k) of REAL a, failing for NaN or out of range
                call seti(d, real_to_int(aint(getr(a)), k))
            case (OP_NINT)
                call seti(d, real_to_int(anint(getr(a)), k))
            case (OP_FLOOR)
                u = getr(a); w = aint(u)
                if (w > u) w = w - 1
                call seti(d, real_to_int(w, k))
            case (OP_CEILING)
                u = getr(a); w = aint(u)
                if (w < u) w = w + 1
                call seti(d, real_to_int(w, k))

            ! ---------------------------------------------------- LOGICAL
            case (OP_LNOT); call setl(d, .not. getl(a))
            case (OP_LEQV); call setl(d, getl(a) .eqv. getl(b))
            case (OP_LNEQV); call setl(d, getl(a) .neqv. getl(b))

            ! ---------------------------------------------------- counted DO
            case (OP_DO_TRIP)
                ! d = trip count slot; a, b, c = start, end, step slots
                call seti(d, trip_count(geti(a), geti(b), geti(c)))
            case (OP_DO_TEST)
                ! DO loop entry: jump to b when the trip count in slot a is not positive
                if (geti(a) <= 0) pc = b - 1
            case (OP_DO_NEXT)
                ! a = trip count, b = DO variable, c = step; jump to d while trips remain
                ib(a) = ib(a) - 1
                if (ib(a) > 0) then
                    ! Trips remain, so the next value is within the loop's range:
                    ! it cannot overflow. The variable and step are defined.
                    ib(b) = ib(b) + ib(c)
                    pc = d - 1
                    cycle
                end if
                x = geti(b); y = geti(c)
                if (add_overflows(x, y, k)) then
                    ! Only possible after the last iteration; the final value is not representable.
                    idf(b) = .false.
                else
                    ib(b) = x + y
                end if
                if (ib(a) > 0) pc = d - 1

            case (OP_PRINT_BEGIN, OP_PRINT_INT, OP_PRINT_REAL, OP_PRINT_LOGICAL, OP_PRINT_STR, OP_PRINT_ARRAY, &
                  OP_PRINT_COMPLEX)
                call print_op(op, d, a, b, c, k)
            case (OP_PRINT_END)
                ! An internal WRITE: d = CHARACTER slot receiving the record of
                ! a scalar file, a = INTEGER slot of its length, b = CHARACTER
                ! slot of its name (for messages); or c = the CHARACTER array
                ! whose elements are the records
                call print_end(d, a, b, c)
            case (OP_STOP)
                ! d = 1 for ERROR STOP, 2 for PAUSE; k = 0 none, 1 INTEGER code
                ! in slot a, 2 string a; b = the LOGICAL slot of QUIET= (0 for none)
                if (d == 2) then
                    call do_pause(k, a)
                else if (b /= 0) then
                    call do_stop(d == 1, k, a, getl(b))
                else
                    call do_stop(d == 1, k, a, .false.)
                end if
            case (OP_CALL_INTRINSIC)
                ! Intrinsic subroutine or function c (an S_ code): d = result, a, b =
                ! operands, k = kind; see call_intrinsic
                call call_intrinsic(c, d, k, a, b)
            case (OP_NATIVE)
                ! Call native module procedure a (b: message string, a = 0); see native_op
                call native_op(a, b)
            case (OP_CALL)
                ! a = entry
                if (csp == size(call_stack)) call grow_call_stack()
                csp = csp + 1
                call_stack(csp) = pc
                pc = a - 1
            case (OP_RET)
                ! Return from a procedure (to the instruction after its OP_CALL)
                pc = call_stack(csp)
                csp = csp - 1
            case (OP_FRAME_SAVE)
                ! Save frame a (a recursive procedure's slots and arrays) on entry
                call frame_save(a)
            case (OP_FRAME_RESTORE)
                ! Restore frame a, saved by OP_FRAME_SAVE, on return
                call frame_restore(a)
            case (OP_AMOVE)
                ! Array d takes over the storage of array a, which becomes empty (an
                ! ALLOCATABLE argument or result moved in or out); b /= 0: MOVE_ALLOC
                call amove(d, a, b /= 0)
            case (OP_BIND_AT)
                ! Dummy d shares array a's storage from element ib(b) + 1 (an element
                ! passed to an explicit-shape or assumed-size dummy)
                call bind_at(d, a, b)
            case (OP_UNBIND_AT)
                ! Undo OP_BIND_AT after the call
                call unbind_at(d, a)
            case (OP_REBOUND)
                ! Dummy d, bound by OP_BIND_AT or OP_BIND, takes the bounds OP_ADIM
                ! gave (k = 1: the last extent is the rest of the actual's elements)
                call rebound(d, k)
            case (OP_IORAISE)
                ! An I/O error with no IOSTAT= to receive it: stop with its message
                call fail(rd_msg)
            case (OP_PNULLIFY)
                ! NULLIFY array pointer a
                call reset_entry(a)
            case (OP_PASSOC:OP_PASSOC_TEST, OP_PDEALLOC)
                ! Array pointer association, ASSOCIATED, DEALLOCATE: see pointer_op
                call pointer_op(op, d, a, b, c, k)
            case (OP_HEAP_GROW)
                ! Column a of a heap (a leaf array) grows to hold the objects counted in
                ! slot b
                call heap_grow(a, geti(b))
            case (OP_HALLOC, OP_HFREE)
                ! A new object in the heap of root type a (handle into slot d; b: the
                ! count slot), or object ib(b) freed: see heap_alloc
                call heap_alloc(op, d, a, b)
            case (OP_HROW_COPY)
                ! Object ib(c) of the heap of root type a copied into object ib(b)
                call row_copy(a, geti(b), geti(c))
            case (OP_ANY_FREE, OP_ANY_CLONE)
                ! CLASS(*) value a: free its object, or copy it into new value d
                call any_op(op, d, a)
            case (OP_DISPATCH)
                ! a = dispatch table, b = slot with the dynamic type
                x = geti(b)
                if (x < 1 .or. x > size(prog%dtabs(a)%pc)) call fail('internal error: bad dynamic type')
                if (prog%dtabs(a)%pc(x) == 0) call fail(prog%dtabs(a)%what//' has no procedure for '// &
                                                          prog%type_names(x)%s)
                if (csp == size(call_stack)) call grow_call_stack()
                csp = csp + 1
                call_stack(csp) = pc
                pc = prog%dtabs(a)%pc(x) - 1
            case (OP_ASSIGN_ALLOC)
                ! ALLOCATABLE array d = array a, reallocated to a's shape as needed
                call assign_alloc(d, a)
            case (OP_CDEFINED)
                ! ALLOCATED of a deferred-length CHARACTER scalar: whether it has a value
                lb(d) = cdf(a); ldf(d) = .true.
            case (OP_UNDEF)
                ! a = slot, b = bank: the slot becomes undefined (a local on entry);
                ! c = 1: a local, which -finit-... may give a value instead
                if (c == 1 .and. finit_bank(b)) then
                    call finit_scalar(a, b)
                else
                    select case (b)
                    case (BANK_INT); idf(a) = .false.
                    case (BANK_REAL); rdf(a) = .false.
                    case (BANK_COMPLEX); zdf(a) = .false.
                    case (BANK_CHAR); cdf(a) = .false.
                    case default; ldf(a) = .false.
                    end select
                end if
            case (OP_CALLP)
                ! Call through a procedure value: slot a holds the procedure's number in
                ! table b (prog%ptabs); c = message string when it is null
                x = geti(a)
                if (x < 0) x = prog%pfwd(-x)
                if (x <= 0) call fail(prog%strings(c)%s)
                if (prog%ptabs(b)%pc(x) == 0) call fail(prog%ptabs(b)%what)
                if (csp == size(call_stack)) call grow_call_stack()
                csp = csp + 1
                call_stack(csp) = pc
                pc = prog%ptabs(b)%pc(x) - 1
            case (OP_HCHECK)
                ! Before ALLOCATE of an object held by a handle: d = .true. when the
                ! handle value a is 0 (not allocated). Otherwise it is already
                ! allocated: STAT 5014 into slot b, or without STAT= (b = 0) fail
                ! with string c
                if (geti(a) == 0) then
                    call setl(d, .true.)
                else
                    if (b == 0) call fail(prog%strings(c)%s)
                    call seti(b, 5014_i8)
                    call setl(d, .false.)
                end if
            case (OP_RESULT_DEF)
                ! a = result slot (b = bank) or array (b = 0); c = message string
                call check_result(a, b, c)
            case (OP_CMOV:OP_ACLEN)
                call char_op(op, d, a, b, c, k)
            case (OP_READ_BEGIN:OP_READ_OPTS)
                call read_op(op, d, a, b, c, k)
            case (OP_READ_COMPLEX)
                call read_op(op, d, a, b, c, k)
            case (OP_ZADD:OP_MOVZ)
                call complex_op(op, d, a, b, c, k)
            case (OP_WRITE_OPTS)
                ! a = IOMSG= slot of the next output statement, b = slot of
                ! its ADVANCE= value when not a constant
                next_wr_advance = b
                next_wr_iomsg = a
            case (OP_IO_MODE)
                ! A connection mode (DECIMAL=, ROUND=, ... ; specifier code a) for the
                ! next data transfer statement, from string slot b
                ! (POS=, a = IO_POS: the position from INTEGER slot b.)
                if (a == IO_POS) then
                    pend_pos = geti(b)
                    if (pend_pos < 1) call fail('POS= must be positive, not '//int_str(pend_pos))
                else
                    pend_mode(a) = mode_value(a, getc(b), 'a READ or WRITE statement')
                end if
            case (OP_SHIFT_OPTS)
                ! Array SHIFT (a) and BOUNDARY (b) arguments, or 0, for the next
                ! OP_CSHIFT or OP_EOSHIFT
                shift_arr = a
                bound_arr = b
            case (OP_FAIL_MSG)
                ! Stop with the run-time error message in string slot a
                call fail(cb(a)%s)
            case (OP_VIEW)
            ! d = handle slot, a = type, b = first of c array pointers: a view
            call make_view(d, a, b, c)
        case (OP_ZASREAL)
                ! (--complex-as-real) Array d from array a, COMPLEX as REAL pairs or the
                ! reverse; k = mode: see complex_as_real
                call complex_as_real(d, a, k)
            case (OP_AFILL_PAT)
                ! Fill array a with array b's elements repeated (a component's default
                ! array value, given to each element of an array of structures)
                block
                    integer(i8) :: ii, np
                    np = arrs(b)%n
                    if (np > 0) then
                        do ii = 1, arrs(a)%n
                            call copy_one(a, ii, b, mod(ii - 1, np) + 1)
                        end do
                        if (arrs(a)%tracked) arrs(a)%ndef = arrs(a)%n
                        if (associated(arrs(a)%def)) arrs(a)%def = .true.
                    end if
                end block
            case (OP_OUT_OF_RANGE)
                ! d = OUT_OF_RANGE(a, mold): see out_of_range_op
                call setl(d, out_of_range_op(a, b, c, k))
            case (OP_BESSEL3)
                ! d = BESSEL_JN or BESSEL_YN(n1 = a, n2 = b, x = c), a rank-1 array.
                ! k = 10*kind + (0 for JN, 1 for YN), + 1000 for constant arguments
                ! (folded with the recurrence gfortran uses at compile time; REAL(16)
                ! by the host's real(16) functions, held in zv)
                block
                    integer(i8) :: lo1(MAX_RANK), ex1(MAX_RANK), n1, n2, q
                    n1 = geti(a)
                    n2 = geti(b)
                    if (n1 < 0) call fail('N1 of BESSEL_'//merge('JN', 'YN', mod(k, 10) == 0)//' is negative')
                    lo1 = 1
                    ex1 = 0
                    ex1(1) = max(0_i8, n2 - n1 + 1)
                    call arr_allocate(d, lo1, ex1, .false.)
                    if (ex1(1) > 0 .and. mod(k, 1000)/10 == 16 .and. k >= 1000 .and. getq(c) == 0) then
                        ! (Folded, as gfortran folds them: J0(0) = 1, Jn(0) = 0,
                        ! Yn(0) = -Infinity; its library gives 1 for J1(0) too.)
                        do q = 1, ex1(1)
                            if (mod(k, 10) == 0) then
                                arrs(d)%zv(q) = transfer(merge(1.0_qp, 0.0_qp, n1 + q - 1 == 0), (0.0_dp, 0.0_dp))
                            else
                                arrs(d)%zv(q) = transfer(ieee_value(1.0_qp, ieee_negative_inf), (0.0_dp, 0.0_dp))
                            end if
                        end do
                    else if (ex1(1) > 0 .and. mod(k, 1000)/10 == 16) then
                        if (mod(k, 10) == 0) then
                            arrs(d)%zv(1:ex1(1)) = transfer(bessel_jn(int(n1), int(n2), getq(c)), (0.0_dp, 0.0_dp), &
                                                            ex1(1))
                        else
                            arrs(d)%zv(1:ex1(1)) = transfer(bessel_yn(int(n1), int(n2), getq(c)), (0.0_dp, 0.0_dp), &
                                                            ex1(1))
                        end if
                    else if (ex1(1) > 0 .and. k >= 1000) then
                        call bessel_fold(d, int(n1), int(n2), getr(c), mod(k, 1000))
                    else if (ex1(1) > 0) then
                        if (k/10 == 4) then
                            if (mod(k, 10) == 0) then
                                arrs(d)%rv(1:ex1(1)) = real(bessel_jn(int(n1), int(n2), real(getr(c), kind=sp)), kind=dp)
                            else
                                arrs(d)%rv(1:ex1(1)) = real(bessel_yn(int(n1), int(n2), real(getr(c), kind=sp)), kind=dp)
                            end if
                        else
                            if (mod(k, 10) == 0) then
                                arrs(d)%rv(1:ex1(1)) = bessel_jn(int(n1), int(n2), getr(c))
                            else
                                arrs(d)%rv(1:ex1(1)) = bessel_yn(int(n1), int(n2), getr(c))
                            end if
                        end if
                    end if
                end block
            case (OP_LOC_OPTS)
                ! MASK array a (or 0), VALUE slot b (FINDLOC), BACK c = 1, and a scalar
                ! MASK slot k, for the next OP_LOC_DIM or location intrinsic
                loc_mask = a
                loc_value = b
                loc_back = c == 1
                loc_mask_scalar = k
            case (OP_LOC_DIM)
                ! MAXLOC, MINLOC or FINDLOC (c = 1, 2, 3) of array a along DIM in slot b,
                ! into array d
                call loc_dim(d, a, int(geti(b)), c)
                loc_mask = 0
                loc_value = 0
                loc_back = .false.
                loc_mask_scalar = 0
            case (OP_NML_ITEM)
                ! A NAMELIST group's object for the next OP_NML_WRITE or OP_NML_READ:
                ! name in string slot a, storage b (a slot, or an array when c = 1;
                ! c = 2: a deferred-length CHARACTER scalar), k = bank*100 + kind
                if (.not. allocated(nml_ents)) allocate (nml_ents(16))
                if (nnml == size(nml_ents)) then
                    block
                        type(nml_ent_t), allocatable :: tmp(:)
                        allocate (tmp(2*nnml))
                        tmp(1:nnml) = nml_ents(1:nnml)
                        call move_alloc(tmp, nml_ents)
                    end block
                end if
                nnml = nnml + 1
                nml_ents(nnml)%name = cb(a)%s
                nml_ents(nnml)%store = b
                nml_ents(nnml)%flags = c
                nml_ents(nnml)%bank = k/100
                nml_ents(nnml)%kind = mod(k, 100)
            case (OP_NML_WRITE)
                ! Write the group named in string slot a (objects from OP_NML_ITEM)
                call nml_write(cb(a)%s)
                nnml = 0
            case (OP_NML_READ)
                ! Read the group named in string slot a (objects from OP_NML_ITEM)
                call nml_read(cb(a)%s)
                nnml = 0
            case (OP_IOSPEC)
                ! Specifier a (an IO_ code) of the next OPEN, CLOSE, INQUIRE, ...: its
                ! value's slot b and flags c
                io_slot(a) = b
                io_flag(a) = c
            case (OP_IOCTL)
                ! Run file-control statement a (OPEN, CLOSE, INQUIRE, REWIND, ...) with the
                ! specifiers given by OP_IOSPEC
                call io_control(a)
            case (OP_ADIM:199, OP_SEC_OFFSETS)
                ! Array instructions are in their own routine, which keeps this
                ! dispatch loop small enough for the compiler to inline the slot
                ! accessors into it.
                call array_op(op, d, a, b, c, k)
            case default
                call fail('internal error: unknown opcode '//int_str(int(op, kind=i8)))
            end select
        end do
    end subroutine vm_run

    ! ------------------------------------------------------------ intrinsic subroutines
    !> The host compiler's own routines are called with arguments of the
    !> program's kinds, so results (and the random number sequence) are the same
    !> as in a program compiled by that compiler.
    !> S_GNU_CLOCK's parts (see sf_bytecode): what 1 ETIME, 2 DTIME (CPU
    !> times, in single precision, as gfortran's), 4 LTIME or 5 GMTIME of the
    !> time in the slot a, 6 ITIME, 7 IDATE; 3 (TIME) has none.
    subroutine gnu_clock(what, a)
        integer, intent(in) :: what
        integer, intent(in), optional :: a
        real(c_double) :: user, sys
        integer :: v(8)
        select case (what)
        case (1, 2)
            call c_cpu_times(user, sys)
            gnu_rparts = [real(real(user, kind=sp), kind=dp), real(real(sys, kind=sp), kind=dp)]
            if (what == 2 .and. user >= 0) then
                gnu_rparts = gnu_rparts - gnu_dtime_last
                gnu_dtime_last = [real(real(user, kind=sp), kind=dp), real(real(sys, kind=sp), kind=dp)]
            end if
        case (4, 5)
            if (c_time_parts(int(geti(a), kind=c_int64_t), merge(1_c_int, 0_c_int, what == 4), gnu_iparts) == 0) &
                gnu_iparts = 0
        case (6, 7)
            call date_and_time(values=v)
            if (what == 6) then
                gnu_iparts(1:3) = v(5:7)
            else
                gnu_iparts(1:3) = [v(3), v(2), v(1)]
            end if
        end select
    end subroutine gnu_clock

    recursive subroutine call_intrinsic(which, s, k, a, b)
        !GCC$ ATTRIBUTES NOINLINE :: call_intrinsic
        ! a: the slot of an input (an argument number, a variable's name);
        ! b: a second one (or 0).
        integer, intent(in) :: which, s, k, a, b
        real(sp) :: x4
        real(dp) :: x8
        integer(i4) :: n4
        integer(i8) :: n8
        select case (which)
        case (S_RANDOM_NUMBER, S_CPU_TIME)
            if (k == 4) then
                if (which == S_RANDOM_NUMBER) then
                    call random_number(x4)
                else
                    call cpu_time(x4)
                end if
                x8 = real(x4, kind=dp)
            else
                if (which == S_RANDOM_NUMBER) then
                    call random_number(x8)
                else
                    call cpu_time(x8)
                end if
            end if
            rb(s) = x8
            rdf(s) = .true.
        case (S_RANDOM_SEED)
            call random_seed()
        case (S_SEED_SIZE)
            call random_seed(size=n4)
            ib(s) = n4
            idf(s) = .true.
        case (S_SEED_PUT, S_SEED_GET)
            call seed_array(which, s)
        case (S_GETCWD:S_ENV_STATUS)
            call command_line_op(which, s, a)
        case (S_EXEC_RUN)
            ! k = 1 when CMDSTAT= is given (otherwise a failure stops the program)
            flush (output_unit)
            exec_msg = repeat(' ', 512)
            exec_cmdstat = 0
            exec_exit = 0
            call execute_command_line(getc(a), exitstat=exec_exit, cmdstat=exec_cmdstat, cmdmsg=exec_msg)
            if (exec_cmdstat /= 0 .and. k == 0) call fail('EXECUTE_COMMAND_LINE could not run "'//getc(a)//'": '// &
                                                          trim(exec_msg))
        case (S_NORM2)
            ! NORM2 of the whole array a, of kind k.
            if (.not. arrs(a)%alloc) call not_allocated(a)
            call require_defined(a)
            if (k == 16) then
                ! (REAL(16): gfortran's own NORM2 of real(16).)
                call setq(s, norm2(transfer(arrs(a)%zv(1:arrs(a)%n), 0.0_qp, arrs(a)%n)))
                return
            end if
            rb(s) = norm2_of(arrs(a)%rv, 1_i8, 1_i8, arrs(a)%n, k, .true.)
            rdf(s) = .true.
        case (S_EXTENDS)
            ! Whether type ib(a) is type ib(b) or extends it (see sf_bytecode).
            block
                integer(i8) :: ta, tm
                logical :: yes
                ta = geti(a)
                tm = geti(b)
                yes = tm == 0
                do while (ta > 0 .and. .not. yes)
                    if (ta == tm) yes = .true.
                    if (ta > size(prog%type_parent)) exit
                    ta = prog%type_parent(ta)
                end do
                call setl(s, yes)
            end block
        case (S_PROC_VALUE)
            ! A procedure value, a forward one replaced (see sf_bytecode).
            if (geti(a) < 0) then
                call seti(s, int(prog%pfwd(-geti(a)), kind=i8))
            else
                call seti(s, geti(a))
            end if
        case (S_IRAND, S_RAND, S_SRAND)
            ! gfortran's IRAND, RAND and SRAND (see sf_bytecode).
            if (which == S_SRAND) then
                n8 = int(geti(a), kind=i4)
                gnu_rand_seed = merge(n8, 123459876_i8, n8 /= 0)
                return
            end if
            n8 = 0
            if (b == 1) n8 = int(geti(a), kind=i4)
            if (n8 == 1) then
                gnu_rand_seed = 123459876
            else if (n8 /= 0) then
                gnu_rand_seed = n8
            end if
            ! (16807 times the seed modulo 2**64, then modulo 2**31 - 1; a
            ! negative seed s stands for 2**64 + s, and 2**64 is 4 modulo
            ! 2**31 - 1.)
            if (gnu_rand_seed >= 0) then
                gnu_rand_seed = mod(16807_i8*gnu_rand_seed, MAX4)
            else
                gnu_rand_seed = modulo(4_i8 + 16807_i8*gnu_rand_seed, MAX4)
            end if
            if (which == S_IRAND) then
                ib(s) = gnu_rand_seed
                idf(s) = .true.
            else
                ! (The number less one, its low 9 bits cleared, over 2**31:
                ! exact in single precision.)
                rb(s) = real(iand(gnu_rand_seed - 1, not(511_i8)), kind=dp)/2147483648.0_dp
                rdf(s) = .true.
            end if
        case (S_GNU_CLOCK)
            call gnu_clock(b, a)
            if (b <= 2) then
                rb(s) = real(real(gnu_rparts(1), kind=sp) + real(gnu_rparts(2), kind=sp), kind=dp)
                rdf(s) = .true.
            else if (b == 3) then
                call seti(s, int(c_time_now(), kind=i8))
            end if
        case (S_GNU_PART)
            if (k == 4) then
                rb(s) = gnu_rparts(b)
                rdf(s) = .true.
            else
                call seti(s, int(gnu_iparts(b), kind=i8))
            end if
        case (S_GNU_CTIME)
            ! As C's asctime: "Wed Dec 16 08:04:38 2026", the day blank-padded.
            block
                character(3), parameter :: days(0:6) = ['Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat'], &
                    months(0:11) = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec']
                character(40) :: buf
                integer(c_int) :: tp(9)
                integer(c_int64_t) :: t
                if (b == 1) then
                    t = c_time_now()
                else
                    t = geti(a)
                end if
                if (c_time_parts(t, 1_c_int, tp) == 0) tp = 0
                write (buf, '(a, 1x, a, i3, 1x, i2.2, ":", i2.2, ":", i2.2, 1x, i0)') days(modulo(tp(7), 7)), &
                    months(modulo(tp(5), 12)), tp(4), tp(3), tp(2), tp(1), tp(6) + 1900
                cb(s)%s = trim(buf)
                cdf(s) = .true.
            end block
        case (S_GNU_SLEEP)
            flush (output_unit)
            if (geti(a) > 0) call c_sleep_ms(int(min(geti(a), 2000000_i8)*1000, kind=c_int))
        case (S_GNU_ABORT)
            ! As libgfortran: a message on standard error, then C's abort.
            flush (output_unit)
            write (error_unit, '(/, a)') 'Program aborted. Backtrace:'
            call call_intrinsic(S_BACKTRACE, 0, 0, 0, 0)
            flush (error_unit)
            call c_abort()
        case (S_BACKTRACE)
            ! The line of this call and of each active call, innermost first.
            block
                character(:), allocatable :: where
                integer :: f, at
                flush (output_unit)
                call place(prog%line(pc), where, at)
                write (error_unit, '(a)') '#0  '//where//':'//int_str(int(at, kind=i8))
                do f = csp, 1, -1
                    call place(prog%line(call_stack(f)), where, at)
                    write (error_unit, '(a)') '#'//int_str(int(csp - f + 1, kind=i8))//'  '//where//':'// &
                        int_str(int(at, kind=i8))
                end do
            end block
        case (S_ARR_TYPE)
            ! The dynamic type of CLASS(*) array a: its bank*32 + its kind, or
            ! ANY_ARR_DT + the derived type of the objects of its handles.
            if (arrs(a)%dyn_dt > 0) then
                call seti(s, int(ANY_ARR_DT + arrs(a)%dyn_dt, kind=i8))
            else
                call seti(s, int(arrs(a)%bank*32 + arrs(a)%kind, kind=i8))
            end if
        case (S_ARR_SET_DT)
            ! Array a holds handles to objects of derived type k (for CLASS(*)).
            arrs(a)%dyn_dt = k
        case (S_ARR_SET_TYPE)
            ! Unallocated CLASS(*) array a takes intrinsic type k (bank*32 + kind).
            if (.not. arrs(a)%alloc) then
                arrs(a)%bank = k/32
                arrs(a)%kind = mod(k, 32)
                arrs(a)%dyn_dt = 0
            end if
        case (S_ARR_ASSIGN_ANY)
            ! ALLOCATABLE CLASS(*) array a = array b of intrinsic type (or
            ! CLASS(*)): a takes b's type, bounds and values.
            if (a /= b) then
                if (.not. arrs(b)%alloc) call not_allocated(b)
                call require_defined(b)
                if (arrs(a)%alloc) call arr_free(a)
                arrs(a)%bank = arrs(b)%bank
                arrs(a)%kind = arrs(b)%kind
                arrs(a)%dyn_dt = arrs(b)%dyn_dt
                arrs(a)%clen = arrs(b)%clen
                if (arrs(b)%bank == BANK_CHAR .and. arrs(b)%clen < 0) arrs(a)%clen = element_len(b)
                call arr_allocate(a, arrs(b)%lo, arrs(b)%ext, .false.)
                call copy_elements(b, a)
            end if
        case (S_ARR_TYPE_LIKE)
            ! Unallocated CLASS(*) array a takes the dynamic type of array b.
            if (.not. arrs(a)%alloc) then
                arrs(a)%bank = arrs(b)%bank
                arrs(a)%kind = arrs(b)%kind
                arrs(a)%dyn_dt = arrs(b)%dyn_dt
                arrs(a)%clen = arrs(b)%clen
            end if
        case (S_ENUM_MAKE)
            ! An enumeration constructor: ordinal geti(a) of k enumerators.
            ! (b = 1: a value read.)
            n8 = geti(a)
            if (n8 < 1 .or. n8 > k) then
                if (b == 1) call fail('the value '//int_str(n8)//' read for an enumeration type is not from 1 to '// &
                                      int_str(int(k, kind=i8)))
                call fail('the ordinal '//int_str(n8)//' of an enumeration constructor is not from 1 to '// &
                          int_str(int(k, kind=i8)))
            end if
            call seti(s, n8)
        case (S_ENUM_NEXT, S_ENUM_PREV)
            ! NEXT or PREVIOUS of enumerator geti(a) of k; STAT slot b (or 0).
            n8 = geti(a) + merge(1, -1, which == S_ENUM_NEXT)
            if (n8 < 1 .or. n8 > k) then
                if (b == 0) call fail(trim(merge('NEXT    ', 'PREVIOUS', which == S_ENUM_NEXT))// &
                                      ' of the '//trim(merge('last ', 'first', which == S_ENUM_NEXT))// &
                                      ' enumerator of its type')
                call seti(b, 1_i8)
                n8 = geti(a)
            else if (b /= 0) then
                call seti(b, 0_i8)
            end if
            call seti(s, n8)
        case (S_CONTIG_ARR, S_CONTIG_SEC)
            ! IS_CONTIGUOUS of array a or of the current section.
            lb(s) = contiguous_now(merge(a, 0, which == S_CONTIG_ARR))
            ldf(s) = .true.
        case (S_DENSE)
            ! A CONTIGUOUS dummy: a copy in gfortran, so contiguous.
            arrs(a)%strided = .false.
        case (S_EXEC_EXIT)
            call seti(s, int(exec_exit, kind=i8))
        case (S_EXEC_WAIT)
            ! (SYSTEM's STATUS outside Windows: what the C library's system
            ! returns, a wait status, the exit status times 256.)
            call seti(s, merge(256*int(exec_exit, kind=i8), int(exec_exit, kind=i8), exec_exit >= 0 .and. exec_exit <= 255))
        case (S_EXEC_CMDSTAT)
            call seti(s, int(exec_cmdstat, kind=i8))
        case (S_EXEC_MSG)
            cb(s)%s = trim(exec_msg)
            cdf(s) = .true.
        case (S_DT_NOW)
            call date_and_time(dt_date, dt_time, dt_zone, dt_values)
        case (S_DT_DATE, S_DT_TIME, S_DT_ZONE)
            select case (which)
            case (S_DT_DATE); cb(s)%s = dt_date
            case (S_DT_TIME); cb(s)%s = dt_time
            case default; cb(s)%s = dt_zone
            end select
            cdf(s) = .true.
        case (S_DT_VALUES)
            if (.not. arrs(s)%alloc) call not_allocated(s)
            if (arrs(s)%n < 8) call fail('the VALUES argument of DATE_AND_TIME has '//int_str(arrs(s)%n)// &
                                         ' elements; it needs at least 8')
            do n8 = 1, 8
                arrs(s)%iv(n8) = dt_values(n8)
                call mark_defined(s, n8)
            end do
        case (S_CLOCK_COUNT, S_CLOCK_RATE, S_CLOCK_MAX)
            if (k == 4) then
                select case (which)
                case (S_CLOCK_COUNT); call system_clock(count=n4)
                case (S_CLOCK_RATE); call system_clock(count_rate=n4)
                case default; call system_clock(count_max=n4)
                end select
                n8 = n4
            else
                select case (which)
                case (S_CLOCK_COUNT); call system_clock(count=n8)
                case (S_CLOCK_RATE); call system_clock(count_rate=n8)
                case default; call system_clock(count_max=n8)
                end select
            end if
            ib(s) = n8
            idf(s) = .true.
        case (S_IEEE_IS_NAN:S_IEEE_MIN_MAG)
            call ieee_op(which, s, k, a, b)
        case (S_CLOC_SLOT, S_CLOC_ELEM, S_CF_POINTER, S_LOC_SLOT, S_LOC_ELEM)
            call c_pointer_op(which, s, k, a, b)
        case default
            call fail('internal error: unknown intrinsic subroutine')
        end select
    end subroutine call_intrinsic

    !> C_LOC and C_F_POINTER (see S_CLOC_SLOT): a C pointer is the address of
    !> a slot or of an array element in sfort's own storage, which C_F_POINTER
    !> makes the storage of a Fortran pointer.
    subroutine c_pointer_op(which, s, k, a, b)
        !GCC$ ATTRIBUTES NOINLINE :: c_pointer_op
        integer, intent(in) :: which, s, k, a, b
        integer(i8) :: addr, off, n
        integer :: dm, h, code
        type(c_ptr) :: cp
        select case (which)
        case (S_CLOC_SLOT)
            ! (Changes through a pointer C_F_POINTER gives are not seen, so
            ! the object counts as defined from now on, as a pointer's
            ! target does.)
            select case (b)
            case (BANK_INT); cp = c_loc(ib(a)); idf(a) = .true.
            case (BANK_REAL); cp = c_loc(rb(a)); rdf(a) = .true.
            case (BANK_COMPLEX); cp = c_loc(zb(a)); zdf(a) = .true.
            case (BANK_CHAR); cp = c_loc(cb(a)); cdf(a) = .true.
            case default; cp = c_loc(lb(a)); ldf(a) = .true.
            end select
            addr = transfer(cp, addr)
            call remember(addr, k)
            ib(s) = addr
            idf(s) = .true.
        case (S_CLOC_ELEM)
            if (.not. arrs(a)%alloc) call not_allocated(a)
            off = geti(b) + 1
            if (off < 1 .or. off > arrs(a)%n) call fail('the argument of C_LOC is outside its array')
            call untrack(a)
            select case (arrs(a)%bank)
            case (BANK_INT); cp = c_loc(arrs(a)%iv(off))
            case (BANK_REAL); cp = c_loc(arrs(a)%rv(off))
            case (BANK_COMPLEX); cp = c_loc(arrs(a)%zv(off))
            case (BANK_CHAR); cp = c_loc(arrs(a)%sv(off))
            case default; cp = c_loc(arrs(a)%lv(off))
            end select
            addr = transfer(cp, addr)
            call remember(addr, k)
            ib(s) = addr
            idf(s) = .true.
        case (S_LOC_SLOT)
            ! (LOC: k, the object's size in bytes, see S_LOC_SLOT.)
            select case (b)
            case (BANK_INT); addr = scaled(c_loc(ib(a)), storage_size(ib(a))/8)
            case (BANK_REAL); addr = scaled(c_loc(rb(a)), storage_size(rb(a))/8)
            case (BANK_COMPLEX); addr = scaled(c_loc(zb(a)), storage_size(zb(a))/8)
            case (BANK_CHAR); addr = scaled(c_loc(cb(a)), 0)
            case default; addr = scaled(c_loc(lb(a)), storage_size(lb(a))/8)
            end select
            ib(s) = addr
            idf(s) = .true.
        case (S_LOC_ELEM)
            if (.not. arrs(a)%alloc) call not_allocated(a)
            off = geti(b) + 1
            if (off < 1 .or. off > arrs(a)%n) call fail('the argument of LOC is outside its array')
            select case (arrs(a)%bank)
            case (BANK_INT); addr = scaled(c_loc(arrs(a)%iv(off)), storage_size(arrs(a)%iv(off))/8)
            case (BANK_REAL); addr = scaled(c_loc(arrs(a)%rv(off)), storage_size(arrs(a)%rv(off))/8)
            case (BANK_COMPLEX); addr = scaled(c_loc(arrs(a)%zv(off)), storage_size(arrs(a)%zv(off))/8)
            case (BANK_CHAR); addr = scaled(c_loc(arrs(a)%sv(off)), 0)
            case default; addr = scaled(c_loc(arrs(a)%lv(off)), storage_size(arrs(a)%lv(off))/8)
            end select
            ib(s) = addr
            idf(s) = .true.
        case (S_CF_POINTER)
            addr = geti(a)
            call reset_entry(s)
            ! (C_NULL_PTR: the pointer is disassociated.)
            if (addr == 0) return
            h = int(modulo(addr/8, int(NCLOC, kind=i8)))
            if (cloc_addr(h) == addr) then
                code = cloc_code(h)
                if (code /= k) call fail('C_F_POINTER: the pointer''s type or kind differs from that of the object '// &
                                         'whose address C_LOC gave')
            end if
            n = 1
            arrs(s)%lo = 1
            arrs(s)%ext = 1
            if (b > 0) then
                do dm = 1, b
                    arrs(s)%lo(dm) = pend_lo(dm)
                    arrs(s)%ext(dm) = max(pend_hi(dm) - pend_lo(dm) + 1, 0_i8)
                end do
            end if
            do dm = 1, max(b, 1)
                arrs(s)%mult(dm) = n
                n = n*arrs(s)%ext(dm)
            end do
            cp = transfer(addr, cp)
            select case (arrs(s)%bank)
            case (BANK_INT); call c_f_pointer(cp, arrs(s)%iv, [n])
            case (BANK_REAL); call c_f_pointer(cp, arrs(s)%rv, [n])
            case (BANK_COMPLEX); call c_f_pointer(cp, arrs(s)%zv, [n])
            case (BANK_CHAR); call c_f_pointer(cp, arrs(s)%sv, [n])
            case default; call c_f_pointer(cp, arrs(s)%lv, [n])
            end select
            arrs(s)%clen = prog%arrays(s)%clen
            arrs(s)%n = n
            arrs(s)%ndef = n
            arrs(s)%tracked = .false.
            arrs(s)%owner = .false.
            arrs(s)%alloc = .true.
        end select
    contains
        subroutine remember(ad, cd)
            integer(i8), intent(in) :: ad
            integer, intent(in) :: cd
            integer :: hh
            hh = int(modulo(ad/8, int(NCLOC, kind=i8)))
            cloc_addr(hh) = ad
            cloc_code(hh) = cd
        end subroutine remember

        !> `LOC`: address cp of an element of bsize bytes, scaled to k bytes
        !> (unscaled when either is 0).
        integer(i8) function scaled(cp, bsize)
            type(c_ptr), intent(in) :: cp
            integer, intent(in) :: bsize
            scaled = transfer(cp, scaled)
            if (bsize > 0 .and. k > 0) scaled = scaled/bsize*k
        end function scaled
    end subroutine c_pointer_op

    !> A function of IEEE_ARITHMETIC, computed by the host's, of REAL slots a
    !> and b of kind k. A REAL(4) is kept as a REAL(8), whose class is its
    !> own except for subnormals; a signaling NaN of kind 4 is kept as one of
    !> kind 8, which converting would make quiet.
    subroutine ieee_op(which, s, k, a, b)
        use, intrinsic :: ieee_arithmetic
        integer, intent(in) :: which, s, k, a, b
        real(dp) :: x, y
        real(sp) :: x4, y4
        type(ieee_class_type) :: c
        integer :: j
        real(dp), save :: fma_c = 0
        real(qp), save :: fma_cq = 0
        if (k == 16) then
            call ieee_op16()
            return
        end if
        x = 0
        y = 0
        if (which /= S_IEEE_VALUE) x = getr(a)
        if (b /= 0) then
            if (which == S_IEEE_SCALB) then
                y = 0
            else
                y = getr(b)
            end if
        end if
        x4 = 0
        y4 = 0
        if (k == 4) then
            if (ieee_is_finite(x)) x4 = real(x, kind=sp)
            if (ieee_is_finite(y)) y4 = real(y, kind=sp)
        end if
        select case (which)
        case (S_IEEE_IS_NAN); call setl(s, ieee_is_nan(x))
        case (S_IEEE_IS_FINITE); call setl(s, ieee_is_finite(x))
        case (S_IEEE_IS_NEGATIVE); call setl(s, ieee_is_negative(x))
        case (S_IEEE_SIGNBIT); call setl(s, ieee_signbit(x))
        case (S_IEEE_UNORDERED); call setl(s, ieee_unordered(x, y))
        case (S_IEEE_IS_NORMAL)
            if (k == 4 .and. ieee_is_finite(x)) then
                call setl(s, ieee_is_normal(x4))
            else
                call setl(s, ieee_is_normal(x))
            end if
        case (S_IEEE_CLASS)
            c = ieee_class(x)
            if (k == 4 .and. ieee_is_finite(x)) c = ieee_class(x4)
            do j = 1, 11
                if (c == class_of(j)) exit
            end do
            call seti(s, int(min(j, 11), kind=i8))
        case (S_IEEE_VALUE)
            j = int(geti(a))
            if (k == 4 .and. j /= 1) then
                call setr(s, real(ieee_value(x4, class_of(j)), kind=dp), 4)
            else
                ! (A signaling NaN of kind 4 stays one as kind 8.)
                rb(s) = ieee_value(x, class_of(j))
                rdf(s) = .true.
            end if
        case (S_IEEE_COPY_SIGN); call setr(s, ieee_copy_sign(x, y), k)
        case (S_IEEE_REM); call setr(s, ieee_rem(x, y), k)
        case (S_IEEE_RINT); call setr(s, ieee_rint(x), k)
        case (S_IEEE_NEXT_AFTER)
            ! Y is converted to the kind of X, as by gfortran.
            if (k == 4) then
                call setr(s, real(ieee_next_after(real(x, kind=sp), real(y, kind=sp)), kind=dp), 4)
            else
                call setr(s, ieee_next_after(x, y), 8)
            end if
        case (S_IEEE_LOGB)
            if (k == 4) then
                call setr(s, real(ieee_logb(real(x, kind=sp)), kind=dp), 4)
            else
                call setr(s, ieee_logb(x), 8)
            end if
        case (S_IEEE_SCALB)
            j = int(max(min(geti(b), 100000_i8), -100000_i8))
            if (k == 4) then
                call setr(s, real(ieee_scalb(real(x, kind=sp), j), kind=dp), 4)
            else
                call setr(s, ieee_scalb(x, j), 8)
            end if
        case (S_IEEE_FMA_C)
            fma_c = x
        case (S_IEEE_FMA)
            if (k == 4) then
                call setr(s, real(ieee_fma(real(x, kind=sp), real(y, kind=sp), real(fma_c, kind=sp)), kind=dp), 4)
            else
                call setr(s, ieee_fma(x, y, fma_c), 8)
            end if
        case (S_IEEE_MAX_NUM); call setr(s, ieee_max_num(x, y), k)
        case (S_IEEE_MIN_NUM); call setr(s, ieee_min_num(x, y), k)
        case (S_IEEE_MAX_NUM_MAG); call setr(s, ieee_max_num_mag(x, y), k)
        case (S_IEEE_MIN_NUM_MAG); call setr(s, ieee_min_num_mag(x, y), k)
        case (S_IEEE_MAX:S_IEEE_MIN_MAG)
            ! (F2023's IEEE maximum and minimum: a NaN argument gives a NaN,
            ! and +0 is larger than -0.)
            call setr(s, max_min(which, x, y), k)
        end select
    contains
        !> The same for REAL(16) values (a and b in the COMPLEX bank).
        subroutine ieee_op16()
            real(qp) :: p, q
            p = 0
            q = 0
            if (which /= S_IEEE_VALUE .and. which /= S_IEEE_FMA_C) p = getq(a)
            if (b /= 0 .and. which /= S_IEEE_SCALB) q = getq(b)
            select case (which)
            case (S_IEEE_IS_NAN); call setl(s, ieee_is_nan(p))
            case (S_IEEE_IS_FINITE); call setl(s, ieee_is_finite(p))
            case (S_IEEE_IS_NEGATIVE); call setl(s, ieee_is_negative(p))
            case (S_IEEE_SIGNBIT); call setl(s, ieee_signbit(p))
            case (S_IEEE_UNORDERED); call setl(s, ieee_unordered(p, q))
            case (S_IEEE_IS_NORMAL); call setl(s, ieee_is_normal(p))
            case (S_IEEE_CLASS)
                c = ieee_class(p)
                do j = 1, 11
                    if (c == class_of(j)) exit
                end do
                call seti(s, int(min(j, 11), kind=i8))
            case (S_IEEE_VALUE); call setq(s, ieee_value(p, class_of(int(geti(a)))))
            case (S_IEEE_COPY_SIGN); call setq(s, ieee_copy_sign(p, q))
            case (S_IEEE_REM); call setq(s, ieee_rem(p, q))
            case (S_IEEE_RINT); call setq(s, ieee_rint(p))
            case (S_IEEE_NEXT_AFTER); call setq(s, ieee_next_after(p, q))
            case (S_IEEE_LOGB); call setq(s, ieee_logb(p))
            case (S_IEEE_SCALB); call setq(s, ieee_scalb(p, int(max(min(geti(b), 100000_i8), -100000_i8))))
            case (S_IEEE_FMA_C); fma_cq = getq(a)
            case (S_IEEE_FMA); call setq(s, ieee_fma(p, q, fma_cq))
            case (S_IEEE_MAX_NUM); call setq(s, ieee_max_num(p, q))
            case (S_IEEE_MIN_NUM); call setq(s, ieee_min_num(p, q))
            case (S_IEEE_MAX_NUM_MAG); call setq(s, ieee_max_num_mag(p, q))
            case (S_IEEE_MIN_NUM_MAG); call setq(s, ieee_min_num_mag(p, q))
            case (S_IEEE_MAX:S_IEEE_MIN_MAG); call setq(s, max_min16(which, p, q))
            end select
        end subroutine ieee_op16

        recursive real(qp) function max_min16(w, p, q) result(r)
            integer, intent(in) :: w
            real(qp), intent(in) :: p, q
            if (ieee_is_nan(p) .or. ieee_is_nan(q)) then
                r = p + q
                return
            end if
            select case (w)
            case (S_IEEE_MAX)
                r = merge(p, q, p > q .or. (p == q .and. .not. ieee_signbit(p)))
            case (S_IEEE_MIN)
                r = merge(p, q, p < q .or. (p == q .and. ieee_signbit(p)))
            case (S_IEEE_MAX_MAG)
                if (abs(p) == abs(q)) then
                    r = max_min16(S_IEEE_MAX, p, q)
                else
                    r = merge(p, q, abs(p) > abs(q))
                end if
            case default
                if (abs(p) == abs(q)) then
                    r = max_min16(S_IEEE_MIN, p, q)
                else
                    r = merge(p, q, abs(p) < abs(q))
                end if
            end select
        end function max_min16

        recursive real(dp) function max_min(w, p, q) result(r)
            integer, intent(in) :: w
            real(dp), intent(in) :: p, q
            if (ieee_is_nan(p) .or. ieee_is_nan(q)) then
                r = p + q
                return
            end if
            select case (w)
            case (S_IEEE_MAX)
                r = merge(p, q, p > q .or. (p == q .and. .not. ieee_signbit(p)))
            case (S_IEEE_MIN)
                r = merge(p, q, p < q .or. (p == q .and. ieee_signbit(p)))
            case (S_IEEE_MAX_MAG)
                if (abs(p) == abs(q)) then
                    r = max_min(S_IEEE_MAX, p, q)
                else
                    r = merge(p, q, abs(p) > abs(q))
                end if
            case default
                if (abs(p) == abs(q)) then
                    r = max_min(S_IEEE_MIN, p, q)
                else
                    r = merge(p, q, abs(p) < abs(q))
                end if
            end select
        end function max_min

        type(ieee_class_type) function class_of(ordinal) result(cl)
            integer, intent(in) :: ordinal
            select case (ordinal)
            case (1); cl = ieee_signaling_nan
            case (2); cl = ieee_quiet_nan
            case (3); cl = ieee_negative_inf
            case (4); cl = ieee_negative_normal
            case (5); cl = ieee_negative_denormal
            case (6); cl = ieee_negative_zero
            case (7); cl = ieee_positive_zero
            case (8); cl = ieee_positive_denormal
            case (9); cl = ieee_positive_normal
            case (10); cl = ieee_positive_inf
            case default; cl = ieee_other_value
            end select
        end function class_of
    end subroutine ieee_op

    !> Whether the ADVANCE= value in slot s is 'NO' (it must be 'YES' or 'NO').
    logical function advance_no(s)
        integer, intent(in) :: s
        character(:), allocatable :: v
        v = lower(trim(adjustl(getc(s))))
        if (v /= 'yes' .and. v /= 'no') call fail('ADVANCE= must be "YES" or "NO", not "'//trim(getc(s))//'"')
        advance_no = v == 'no'
    end function advance_no

    !> GETCWD, the command line and environment variables: slot s gets the
    !> value, length or status asked for; a is the argument number or name.
    subroutine command_line_op(which, s, a)
        integer, intent(in) :: which, s, a
        character(4096) :: buf
        character(:), allocatable :: text
        integer :: n, st, ln
        if (.not. allocated(program_name)) program_name = 'sfort'
        if (.not. allocated(program_args)) allocate (program_args(0))
        select case (which)
        case (S_GETCWD, S_GETCWD_STATUS)
            ! a: the length of the variable; a longer directory name fails, as
            ! in gfortran (ERANGE), leaving it blank.
            call getcwd(buf, st)
            if (st == 0 .and. a /= 0) then
                if (len_trim(buf) >= geti(a)) then
                    buf = ''
                    st = 34
                end if
            end if
            if (which == S_GETCWD) then
                cb(s)%s = trim(buf)
                cdf(s) = .true.
            else
                call seti(s, int(st, kind=i8))
            end if
        case (S_ARG_COUNT)
            call seti(s, int(size(program_args), kind=i8))
        case (S_ARG_VALUE, S_ARG_LENGTH, S_ARG_STATUS)
            n = int(geti(a))
            st = 0
            if (n == 0) then
                text = program_name
            else if (n >= 1 .and. n <= size(program_args)) then
                text = program_args(n)%s
            else
                ! (The status gfortran gives.)
                text = ''
                st = 42
            end if
            select case (which)
            case (S_ARG_VALUE); cb(s)%s = text; cdf(s) = .true.
            case (S_ARG_LENGTH); call seti(s, int(len(text), kind=i8))
            case default; call seti(s, int(st, kind=i8))
            end select
        case (S_CMD_VALUE, S_CMD_LENGTH, S_CMD_STATUS)
            text = program_name
            do n = 1, size(program_args)
                text = text//' '//program_args(n)%s
            end do
            select case (which)
            case (S_CMD_VALUE); cb(s)%s = text; cdf(s) = .true.
            case (S_CMD_LENGTH); call seti(s, int(len(text), kind=i8))
            case default; call seti(s, 0_i8)
            end select
        case default
            call get_environment_variable(trim(getc(a)), length=ln, status=st)
            select case (which)
            case (S_ENV_VALUE)
                if (st == 0 .and. ln > 0) then
                    allocate (character(ln) :: text)
                    call get_environment_variable(trim(getc(a)), text)
                else
                    text = ''
                end if
                cb(s)%s = text
                cdf(s) = .true.
            case (S_ENV_LENGTH); call seti(s, int(ln, kind=i8))
            case default; call seti(s, int(st, kind=i8))
            end select
        end select
    end subroutine command_line_op

    !> RANDOM_SEED(PUT=) and RANDOM_SEED(GET=) with array a, of default
    !> INTEGER, which must have at least the seed's size.
    subroutine seed_array(which, a)
        integer, intent(in) :: which, a
        integer :: n
        integer(i8) :: i
        integer, allocatable :: seed(:)
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call random_seed(size=n)
        if (arrs(a)%n < n) call fail('the '//merge('PUT', 'GET', which == S_SEED_PUT)//' argument of RANDOM_SEED has '// &
                                     int_str(arrs(a)%n)//' elements; it needs at least '//int_str(int(n, kind=i8)))
        allocate (seed(n))
        if (which == S_SEED_PUT) then
            do i = 1, n
                if (arrs(a)%ndef < arrs(a)%n) then
                    if (.not. arrs(a)%def(i)) call fail('element '//int_str(i)//' of the PUT argument of '// &
                                                        'RANDOM_SEED is undefined')
                end if
            end do
            seed = int(arrs(a)%iv(1:n))
            call random_seed(put=seed)
        else
            call random_seed(get=seed)
            do i = 1, n
                arrs(a)%iv(i) = seed(i)
                call mark_defined(a, i)
            end do
        end if
    end subroutine seed_array

    ! ------------------------------------------------------------ unformatted I/O
    !> Item of an unformatted WRITE: its bytes as gfortran writes them, at the
    !> kind of the item (a LOGICAL is kind bytes, 1 or 0).
    subroutine unf_item(op, a, k)
        integer, intent(in) :: op, a, k
        integer(i8) :: n
        complex(dp) :: z
        select case (op)
        case (OP_PRINT_INT); call add_int(geti(a), k)
        case (OP_PRINT_REAL)
            if (k == 16) then
                call ub_add(transfer(getq(a), repeat(' ', 16)))
            else
                call add_real(getr(a), k)
            end if
        case (OP_PRINT_LOGICAL); call add_int(merge(1_i8, 0_i8, getl(a)), lkind(k))
        case (OP_PRINT_COMPLEX)
            if (k == 16) then
                call ub_add(transfer(getcq(a), repeat(' ', 32)))
                return
            end if
            z = getz(a)
            call add_real(real(z, kind=dp), k)
            call add_real(aimag(z), k)
        case (OP_PRINT_STR); call ub_add(getc(a))
        case default
            if (.not. arrs(a)%alloc) call not_allocated(a)
            call require_defined(a)
            n = arrs(a)%n
            if (n == 0) return
            select case (arrs(a)%bank)
            case (BANK_INT)
                if (arrs(a)%kind == 1) then
                    call ub_add(transfer(int(arrs(a)%iv(1:n), kind=int8), repeat(' ', int(n))))
                else if (arrs(a)%kind == 2) then
                    call ub_add(transfer(int(arrs(a)%iv(1:n), kind=int16), repeat(' ', int(2*n))))
                else if (arrs(a)%kind == 4) then
                    call ub_add(transfer(int(arrs(a)%iv(1:n), kind=i4), repeat(' ', int(4*n))))
                else
                    call ub_add(transfer(arrs(a)%iv(1:n), repeat(' ', int(8*n))))
                end if
            case (BANK_REAL)
                if (arrs(a)%kind == 4) then
                    call ub_add(transfer(real(arrs(a)%rv(1:n), kind=sp), repeat(' ', int(4*n))))
                else
                    call ub_add(transfer(arrs(a)%rv(1:n), repeat(' ', int(8*n))))
                end if
            case (BANK_COMPLEX)
                if (arrs(a)%kind == 4) then
                    call ub_add(transfer(cmplx(arrs(a)%zv(1:n), kind=sp), repeat(' ', int(8*n))))
                else
                    call ub_add(transfer(arrs(a)%zv(1:n), repeat(' ', int(16*n))))
                end if
            case (BANK_CHAR)
                block
                    integer(i8) :: i
                    do i = 1, n
                        call ub_add(arrs(a)%sv(i)%s)
                    end do
                end block
            case default
                if (lkind(arrs(a)%kind) == 4) then
                    call ub_add(transfer(merge(1_i4, 0_i4, arrs(a)%lv(1:n)), repeat(' ', int(4*n))))
                else
                    block
                        integer(i8) :: i
                        do i = 1, n
                            call add_int(merge(1_i8, 0_i8, arrs(a)%lv(i)), lkind(arrs(a)%kind))
                        end do
                    end block
                end if
            end select
        end select
    contains
        !> (Little-endian, as gfortran writes on the systems sfort runs on.)
        subroutine add_int(x, kk)
            integer(i8), intent(in) :: x
            integer, intent(in) :: kk
            select case (kk)
            case (1); call ub_add(achar(iand(x, 255_i8)))
            case (2); call ub_add(achar(iand(x, 255_i8))//achar(iand(shiftr(x, 8), 255_i8)))
            case (4); call ub_add(transfer(int(x, kind=i4), '1234'))
            case default; call ub_add(transfer(x, '12345678'))
            end select
        end subroutine add_int
        subroutine add_real(x, kk)
            real(dp), intent(in) :: x
            integer, intent(in) :: kk
            if (kk == 4) then
                call ub_add(transfer(real(x, kind=sp), '1234'))
            else
                call ub_add(transfer(x, '12345678'))
            end if
        end subroutine add_real
    end subroutine unf_item

    !> The kind of a LOGICAL item or array: k, or 4 for 0 (none recorded).
    pure integer function lkind(k)
        integer, intent(in) :: k
        lkind = k
        if (k /= 1 .and. k /= 2 .and. k /= 8) lkind = 4
    end function lkind

    !> Append s to the bytes of the unformatted WRITE, growing the buffer.
    subroutine ub_add(s)
        character(*), intent(in) :: s
        character(:), allocatable :: big
        integer(i8) :: need
        need = ulen + len(s, kind=i8)
        if (.not. allocated(ubuf)) allocate (character(max(need, 256_i8)) :: ubuf)
        if (need > len(ubuf, kind=i8)) then
            allocate (character(max(need, 2*len(ubuf, kind=i8))) :: big)
            big(1:ulen) = ubuf(1:ulen)
            call move_alloc(big, ubuf)
        end if
        ubuf(ulen + 1:need) = s
        ulen = need
    end subroutine ub_add

    !> Write the bytes of the unformatted WRITE to unit u: as one record, with
    !> its length markers, for a sequential file; as they are on a stream.
    subroutine unf_write(u)
        integer, intent(in) :: u
        integer(i4) :: m
        integer :: p, sz
        character(512) :: msg
        msg = ''
        if (.not. allocated(ubuf)) allocate (character(256) :: ubuf)
        if (is_seq_unit(u)) then
            if (ulen > huge(m)) call fail('records longer than 2147483647 bytes are not supported')
            m = int(ulen, kind=i4)
            write (u, iostat=out_ios, iomsg=msg) m, ubuf(1:ulen), m
            ! The record written is the last one of the file.
            if (out_ios == 0) then
                inquire (unit=u, pos=p, size=sz)
                if (p - 1 < sz) endfile (u)
            end if
        else
            write (u, iostat=out_ios, iomsg=msg) ubuf(1:ulen)
        end if
        if (out_ios /= 0) out_msg = trim(msg)
    end subroutine unf_write

    !> POS= of a READ or WRITE on unit u: the stream is positioned there
    !> before the transfer (F2018 12.6.2.11), by a statement of no items.
    subroutine position_stream(u, stream, what)
        integer, intent(in) :: u
        logical, intent(in) :: stream
        character(*), intent(in) :: what
        integer(i8) :: q
        integer :: ios
        character(512) :: msg
        q = pend_pos
        pend_pos = 0
        if (.not. stream) call fail('POS= is not allowed in a '//what//' on unit '//int_str(int(u, kind=i8))// &
                                    ', which is not connected for stream access')
        msg = ''
        if (what == 'READ') then
            read (u, pos=q, iostat=ios, iomsg=msg)
        else
            write (u, pos=q, iostat=ios, iomsg=msg)
        end if
        if (ios /= 0) call fail(trim(msg))
    end subroutine position_stream

    !> The start of an unformatted READ: the record of a sequential file is
    !> read whole; a stream is read item by item.
    subroutine unf_read_begin()
        integer(i4) :: m, m2
        integer :: ios
        character(512) :: msg
        rd_stream = .not. is_seq_unit(rd_unit)
        rd_rpos = 0
        if (pend_pos /= 0) call position_stream(rd_unit, rd_stream, 'READ')
        if (rd_stream) return
        msg = ''
        read (rd_unit, iostat=ios, iomsg=msg) m
        if (ios == 0 .and. m < 0) call fail('unformatted records longer than 2147483647 bytes are not supported')
        if (ios == 0) then
            if (allocated(rd_rec)) deallocate (rd_rec)
            allocate (character(m) :: rd_rec)
            read (rd_unit, iostat=ios, iomsg=msg) rd_rec, m2
        end if
        if (ios < 0) then
            call read_error(-1, 'end of file on unit '//int_str(int(rd_unit, kind=i8)), 'End of file')
        else if (ios > 0) then
            call read_error(ios, trim(msg))
        end if
    end subroutine unf_read_begin

    !> The next n bytes of the unformatted READ, or .false. after an error.
    logical function unf_bytes(n, b) result(ok)
        integer(i8), intent(in) :: n
        character(:), allocatable, intent(out) :: b
        integer :: ios
        character(512) :: msg
        ok = .false.
        allocate (character(n) :: b)
        if (rd_failed) return
        if (rd_stream) then
            msg = ''
            read (rd_unit, iostat=ios, iomsg=msg) b
            if (ios < 0) then
                call read_error(-1, 'end of file on unit '//int_str(int(rd_unit, kind=i8)), 'End of file')
                return
            else if (ios > 0) then
                call read_error(ios, trim(msg))
                return
            end if
        else
            if (rd_rpos + n > len(rd_rec, kind=i8)) then
                call read_error(5016, 'I/O past end of record on unformatted file')
                return
            end if
            b = rd_rec(rd_rpos + 1:rd_rpos + n)
            rd_rpos = rd_rpos + n
        end if
        ok = .true.
    end function unf_bytes

    !> An item of an unformatted READ, or its end.
    subroutine unf_read_op(op, d, a, k)
        integer, intent(in) :: op, d, a, k
        character(:), allocatable :: b
        integer(i8) :: n, i, w
        integer :: p, sz
        logical :: short
        select case (op)
        case (OP_READ_INT)
            if (.not. unf_bytes(int(k, kind=i8), b)) return
            if (k == 1) then
                call seti(d, int(transfer(b, 0_int8), kind=i8))
            else if (k == 2) then
                call seti(d, int(transfer(b, 0_int16), kind=i8))
            else if (k == 4) then
                call seti(d, int(transfer(b, 0_i4), kind=i8))
            else
                call seti(d, transfer(b, 0_i8))
            end if
        case (OP_READ_REAL)
            if (.not. unf_bytes(int(k, kind=i8), b)) return
            if (k == 4) then
                call setr(d, real(transfer(b, 0.0_sp), kind=dp), 4)
            else if (k == 16) then
                call setq(d, transfer(b, 0.0_qp))
            else
                call setr(d, transfer(b, 0.0_dp), 8)
            end if
        case (OP_READ_LOG)
            if (.not. unf_bytes(int(lkind(k), kind=i8), b)) return
            call setl(d, verify(b, achar(0)) /= 0)
        case (OP_READ_COMPLEX)
            if (.not. unf_bytes(int(2*k, kind=i8), b)) return
            if (k == 16) then
                call setcq(d, transfer(b, (0.0_qp, 0.0_qp)))
            else if (k == 4) then
                call setz(d, cmplx(transfer(b, (0.0_sp, 0.0_sp)), kind=dp), 4)
            else
                call setz(d, transfer(b, (0.0_dp, 0.0_dp)), 8)
            end if
        case (OP_READ_CHAR)
            if (.not. unf_bytes(len(cb(d)%s, kind=i8), b)) return
            cb(d)%s = b
            cdf(d) = .true.
        case (OP_READ_ARRAY)
            if (.not. arrs(a)%alloc) call not_allocated(a)
            n = arrs(a)%n
            if (n == 0) return
            select case (arrs(a)%bank)
            case (BANK_INT, BANK_REAL, BANK_LOGICAL)
                w = arrs(a)%kind
                if (arrs(a)%bank == BANK_LOGICAL) w = lkind(arrs(a)%kind)
                ! On a stream, as in gfortran, the elements before the end of
                ! the file are read, then the end of file is reported.
                short = .false.
                if (rd_stream) then
                    inquire (unit=rd_unit, pos=p, size=sz)
                    if (sz >= 0 .and. int(sz - p + 1, kind=i8) < w*n) then
                        n = max(int(sz - p + 1, kind=i8), 0_i8)/w
                        short = .true.
                    end if
                end if
                if (n == 0) then
                    if (short) call read_error(-1, 'end of file on unit '//int_str(int(rd_unit, kind=i8)), 'End of file')
                    return
                end if
                if (.not. unf_bytes(w*n, b)) return
                select case (arrs(a)%bank)
                case (BANK_INT)
                    if (w == 1) then
                        arrs(a)%iv(1:n) = transfer(b, 0_int8, n)
                    else if (w == 2) then
                        arrs(a)%iv(1:n) = transfer(b, 0_int16, n)
                    else if (w == 4) then
                        arrs(a)%iv(1:n) = transfer(b, 0_i4, n)
                    else
                        arrs(a)%iv(1:n) = transfer(b, 0_i8, n)
                    end if
                case (BANK_REAL)
                    if (w == 4) then
                        arrs(a)%rv(1:n) = transfer(b, 0.0_sp, n)
                    else
                        arrs(a)%rv(1:n) = transfer(b, 0.0_dp, n)
                    end if
                case default
                    ! (Each element: true when any of its w bytes is not 0.)
                    do i = 1, n
                        arrs(a)%lv(i) = verify(b((i - 1)*w + 1:i*w), achar(0)) /= 0
                    end do
                end select
                if (short) then
                    do i = 1, n
                        call mark_defined(a, i)
                    end do
                    call read_error(-1, 'end of file on unit '//int_str(int(rd_unit, kind=i8)), 'End of file')
                    return
                end if
            case (BANK_COMPLEX)
                if (.not. unf_bytes(merge(16, 2*arrs(a)%kind, arrs(a)%kind == 16)*n, b)) return
                if (arrs(a)%kind == 4) then
                    arrs(a)%zv(1:n) = cmplx(transfer(b, (0.0_sp, 0.0_sp), n), kind=dp)
                else
                    arrs(a)%zv(1:n) = transfer(b, (0.0_dp, 0.0_dp), n)
                end if
            case default
                do i = 1, n
                    if (.not. unf_bytes(len(arrs(a)%sv(i)%s, kind=i8), b)) return
                    arrs(a)%sv(i)%s = b
                end do
            end select
            call mark_all_defined(a)
        case (OP_READ_END)
            ! The rest of a sequential record is skipped.
            if (rd_iostat /= 0) call seti(rd_iostat, int(rd_code, kind=i8))
            if (rd_iomsg /= 0 .and. rd_code /= 0) call set_message(rd_iomsg, rd_gmsg)
            rd_iomsg = 0
            rd_unf = .false.
            reading = .false.
            if (rd_nested) call pop_print()
        end select
    end subroutine unf_read_op

    logical function is_seq_unit(u)
        integer, intent(in) :: u
        is_seq_unit = .false.
        if (allocated(seq_units)) is_seq_unit = any(seq_units == u)
    end function is_seq_unit

    subroutine seq_unit_add(u)
        integer, intent(in) :: u
        if (.not. allocated(seq_units)) allocate (seq_units(0))
        if (.not. any(seq_units == u)) seq_units = [seq_units, u]
    end subroutine seq_unit_add

    subroutine seq_unit_remove(u)
        integer, intent(in) :: u
        if (allocated(seq_units)) seq_units = pack(seq_units, seq_units /= u)
    end subroutine seq_unit_remove

    !> BACKSPACE of a sequential unformatted file: back over the record that
    !> ends here, by its trailing length.
    subroutine seq_backspace(u, ios, msg)
        integer, intent(in) :: u
        integer, intent(out) :: ios
        character(*), intent(inout) :: msg
        integer :: p
        integer(i4) :: m
        ios = 0
        inquire (unit=u, pos=p)
        if (p <= 1) return
        read (u, pos=p - 4, iostat=ios, iomsg=msg) m
        if (ios /= 0) return
        read (u, pos=p - 8 - m, iostat=ios, iomsg=msg)
    end subroutine seq_backspace

    !> Output instructions other than PRINT_END, kept out of the dispatch loop.
    subroutine print_end(d, a, b, c)
        !GCC$ ATTRIBUTES NOINLINE :: print_end
        integer, intent(in) :: d, a, b, c
        printing = .false.
        if (unformatted) then
            unformatted = .false.
            call unf_write(out_unit)
            if (wr_iostat /= 0) then
                call seti(wr_iostat, int(out_ios, kind=i8))
            else if (out_ios /= 0) then
                call fail(out_msg)
            end if
            if (wr_iomsg /= 0 .and. out_ios /= 0) call set_message(wr_iomsg, out_msg)
            if (nprint > 0) call pop_print()
            return
        end if
        if (formatted) then
            call fmt_end()
            if (len(fmt_error) > 0) call fail(fmt_error)
            formatted = .false.
            if (capture) call internal_records(fmt_record, fmt_lens(1:fmt_nrec))
        else if (capture) then
            call internal_records(rec(1:rlen), [rlen])
        else
            call put_out(out_unit, rec(1:rlen), out_advance)
        end if
        if (.not. capture) then
            if (wr_iostat /= 0) then
                call seti(wr_iostat, int(out_ios, kind=i8))
            else if (out_ios /= 0) then
                call fail(out_msg)
            end if
            if (wr_iomsg /= 0 .and. out_ios /= 0) call set_message(wr_iomsg, out_msg)
        end if
        capture = .false.
        if (nprint > 0) call pop_print()
    contains
        !> The records of an internal WRITE, one after another in text, record
        !> i of length lens(i), go to the internal file: the scalar d, or the
        !> elements of array c from the first, padded with blanks; elements
        !> after the last record keep their values. A record longer than the
        !> file's is the end-of-record condition and a record more than it
        !> has the end-of-file condition (F2018 12.4: an internal file has
        !> records of its length, as many as its elements); IOSTAT= gets
        !> gfortran's -2 or -1, and the file is not changed.
        subroutine internal_records(text, lens)
            character(*), intent(in) :: text
            integer, intent(in) :: lens(:)
            integer :: l, cap, i, p, code
            character(:), allocatable :: what, why
            if (c /= 0) then
                if (.not. arrs(c)%alloc) call not_allocated(c)
                l = element_len(c)
                cap = int(arrs(c)%n)
                what = 'the elements of "'//aname(c)//'"'
            else
                l = int(geti(a))
                cap = 1
                what = '"'//getc(b)//'"'
            end if
            code = 0
            if (size(lens) > cap) then
                code = -1
                if (c == 0) then
                    why = 'an internal WRITE to a CHARACTER scalar can produce only one record'
                else
                    why = 'the internal WRITE produced '//int_str(int(size(lens), kind=i8))//' records, more than the '// &
                          int_str(int(cap, kind=i8))//' elements of "'//aname(c)//'"'
                end if
            else if (any(lens > l)) then
                code = -2
                why = 'the internal WRITE produced '//int_str(int(maxval(lens), kind=i8))//' characters, more than the '// &
                      'length '//int_str(int(l, kind=i8))//' of '//what
            end if
            if (code /= 0) then
                if (wr_iostat == 0) call fail(why)
                call seti(wr_iostat, int(code, kind=i8))
                if (wr_iomsg /= 0) call set_message(wr_iomsg, trim(merge('End of file  ', 'End of record', code == -1)))
                return
            end if
            ! (An internal WRITE that got here succeeded: IOSTAT= becomes 0.)
            if (wr_iostat /= 0) call seti(wr_iostat, 0_i8)
            if (c == 0) then
                cb(d)%s = fit(text(1:lens(1)), l)
                cdf(d) = .true.
                return
            end if
            p = 0
            do i = 1, size(lens)
                arrs(c)%sv(i)%s = fit(text(p + 1:p + lens(i)), l)
                p = p + lens(i)
                if (arrs(c)%tracked) call mark_defined(c, int(i, kind=i8))
            end do
        end subroutine internal_records
    end subroutine print_end

    !> An output statement interrupted by another I/O statement (an internal
    !> WRITE, or I/O on another unit, done by a function in its list): save it.
    subroutine push_print(unit, internal)
        integer, intent(in) :: unit
        logical, intent(in) :: internal
        integer :: i
        if (.not. internal) then
            do i = 0, nprint
                if (i == 0) then
                    if (.not. capture .and. out_unit == unit) call busy()
                else
                    if (.not. print_stack(i)%capture .and. print_stack(i)%out_unit == unit) call busy()
                end if
            end do
        end if
        if (nprint == size(print_stack)) call fail('output statements are nested too deeply')
        nprint = nprint + 1
        print_stack(nprint)%rec = rec(1:rlen)
        print_stack(nprint)%rlen = rlen
        print_stack(nprint)%out_unit = out_unit
        print_stack(nprint)%out_advance = out_advance
        print_stack(nprint)%wr_iostat = wr_iostat
        print_stack(nprint)%wr_iomsg = wr_iomsg
        print_stack(nprint)%first_item = first_item
        print_stack(nprint)%prev_string = prev_string
        print_stack(nprint)%formatted = formatted
        print_stack(nprint)%capture = capture
        print_stack(nprint)%unformatted = unformatted
        if (unformatted) then
            print_stack(nprint)%ubuf = ubuf(1:ulen)
            print_stack(nprint)%ulen = ulen
        end if
        unformatted = .false.
        if (formatted) then
            call fmt_push()
            print_stack(nprint)%run_format = run_format
        end if
        printing = .false.
        formatted = .false.
        capture = .false.
    contains
        subroutine busy()
            call fail('an I/O statement on unit '//int_str(int(unit, kind=i8))//' was started while another one on '// &
                      'that unit was in progress (by a function called in its list)')
        end subroutine busy
    end subroutine push_print

    !> Resume the output statement that push_print saved.
    subroutine pop_print()
        rlen = print_stack(nprint)%rlen
        rec(1:rlen) = print_stack(nprint)%rec
        out_unit = print_stack(nprint)%out_unit
        out_advance = print_stack(nprint)%out_advance
        wr_iostat = print_stack(nprint)%wr_iostat
        wr_iomsg = print_stack(nprint)%wr_iomsg
        first_item = print_stack(nprint)%first_item
        prev_string = print_stack(nprint)%prev_string
        formatted = print_stack(nprint)%formatted
        capture = print_stack(nprint)%capture
        unformatted = print_stack(nprint)%unformatted
        if (unformatted) then
            ubuf = print_stack(nprint)%ubuf
            ulen = print_stack(nprint)%ulen
        end if
        if (formatted) then
            run_format = print_stack(nprint)%run_format
            call fmt_pop()
        end if
        nprint = nprint - 1
        printing = .true.
    end subroutine pop_print

    !> The output operations (OP_PRINT_BEGIN to OP_PRINT_COMPLEX): the start
    !> of a PRINT or WRITE statement (unit, format, options), one item, an
    !> array, and the end of the record. Formatted items go through the format;
    !> list-directed ones are laid out as gfortran lays them out; unformatted
    !> ones go to unf_item.
    subroutine print_op(op, d, a, b, c, k)
        !GCC$ ATTRIBUTES NOINLINE :: print_op
        integer, intent(in) :: op, d, a, b, c, k
        integer(i8) :: i
        character(:), allocatable :: msg
        integer :: at
        if (unformatted .and. op /= OP_PRINT_BEGIN) then
            call unf_item(op, a, k)
            return
        end if
        if (formatted .and. op /= OP_PRINT_BEGIN) then
            select case (op)
            case (OP_PRINT_INT); call fmt_int(geti(a), k)
            case (OP_PRINT_REAL)
                if (k == 16) then
                    call fmt_real16(getq(a))
                else
                    call fmt_real(getr(a), k)
                end if
            case (OP_PRINT_LOGICAL); call fmt_logical(getl(a))
            case (OP_PRINT_STR); call fmt_string(getc(a))
            case (OP_PRINT_COMPLEX)
                if (k == 16) then
                    call fmt_real16(real(getcq(a), kind=qp))
                    if (len(fmt_error) == 0) call fmt_real16(aimag(getcq(a)))
                else
                    call fmt_real(real(getz(a), kind=dp), k)
                    if (len(fmt_error) == 0) call fmt_real(aimag(getz(a)), k)
                end if
            case default
                ! Each element of an array is one output item.
                if (.not. arrs(a)%alloc) call not_allocated(a)
                call require_defined(a)
                do i = 1, arrs(a)%n
                    select case (arrs(a)%bank)
                    case (BANK_INT); call fmt_int(arrs(a)%iv(i), arrs(a)%kind)
                    case (BANK_REAL); call fmt_real(arrs(a)%rv(i), arrs(a)%kind)
                    case (BANK_COMPLEX)
                        if (arrs(a)%kind == 16) then
                            call fmt_real16(transfer(arrs(a)%zv(i), 0.0_qp))
                        else
                            call fmt_real(real(arrs(a)%zv(i), kind=dp), arrs(a)%kind)
                            if (len(fmt_error) == 0) call fmt_real(aimag(arrs(a)%zv(i)), arrs(a)%kind)
                        end if
                    case (BANK_CHAR)
                        if (arrs(a)%kind == 16) then
                            ! (COMPLEX(16): its bytes.)
                            call fmt_real16(real(transfer(arrs(a)%sv(i)%s, (0.0_qp, 0.0_qp)), kind=qp))
                            if (len(fmt_error) == 0) &
                                call fmt_real16(aimag(transfer(arrs(a)%sv(i)%s, (0.0_qp, 0.0_qp))))
                        else
                            call fmt_string(arrs(a)%sv(i)%s)
                        end if
                    case default; call fmt_logical(arrs(a)%lv(i))
                    end select
                    if (len(fmt_error) > 0) exit
                end do
            end select
            if (len(fmt_error) > 0) call fail(fmt_error)
            return
        end if
        select case (op)
        case (OP_PRINT_BEGIN)
            if (reading) call fail('output cannot start while a READ statement is in progress')
            if (printing) then
                if (iand(c, PB_UNIT_SLOT) /= 0) then
                    call push_print(int(geti(k)), iand(c, PB_INTERNAL) /= 0)
                else
                    call push_print(k, iand(c, PB_INTERNAL) /= 0)
                end if
            end if
            printing = .true.
            rlen = 0
            first_item = .true.
            prev_string = .false.
            ! a = format number, or b = CHARACTER slot holding the format, or
            ! neither for list-directed output; c = PB_ bits; k = unit, or the
            ! slot holding it; d = IOSTAT= slot or 0
            capture = iand(c, PB_INTERNAL) /= 0
            out_advance = iand(c, PB_NO_ADVANCE) == 0
            if (iand(c, PB_UNIT_SLOT) /= 0) then
                out_unit = int(geti(k))
                if (out_unit == 5) call fail('cannot write to unit 5, which is standard input')
            else
                out_unit = k
            end if
            wr_iostat = d
            wr_iomsg = next_wr_iomsg
            next_wr_iomsg = 0
            if (next_wr_advance /= 0) then
                out_advance = .not. advance_no(next_wr_advance)
                next_wr_advance = 0
            end if
            if (.not. capture) out_ios = 0
            unformatted = iand(c, PB_UNFORMATTED) /= 0
            if (unformatted) ulen = 0
            if (pend_pos /= 0) then
                if (.not. unformatted .or. capture) then
                    pend_pos = 0
                    call fail('POS= is supported only in an unformatted WRITE to a stream')
                end if
                call position_stream(out_unit, .not. is_seq_unit(out_unit), 'WRITE')
            end if
            formatted = a /= 0 .or. b /= 0
            if (a /= 0) then
                call check_commas(prog%formats(a))
                call fmt_begin(prog%formats(a), out_unit, capture, out_advance)
            else if (b /= 0) then
                call parse_format(getc(b), run_format, msg, at)
                if (len(msg) > 0) call fail('invalid format "'//trim(getc(b))//'": '//msg)
                call check_commas(run_format)
                call fmt_begin(run_format, out_unit, capture, out_advance)
            end if
            call start_modes(out_unit, capture)
        case (OP_PRINT_INT)
            call put(' '//ld_integer(geti(a), k))
            first_item = .false.; prev_string = .false.
        case (OP_PRINT_REAL)
            if (k == 16) then
                call put(' '//ld_real16(getq(a)))
            else
                call put(' '//ld_real(getr(a), k))
            end if
            first_item = .false.; prev_string = .false.
        case (OP_PRINT_LOGICAL)
            call put(' '//ld_logical(getl(a)))
            first_item = .false.; prev_string = .false.
        case (OP_PRINT_COMPLEX)
            if (k == 16) then
                call put(' '//ld_complex16(getcq(a)))
            else
                call put(' '//ld_complex(getz(a), k))
            end if
            first_item = .false.; prev_string = .false.
        case (OP_PRINT_STR)
            if (cur_delim /= 'NONE') then
                ! DELIM=: quoted, and separated like other items.
                call put(' '//delimited(getc(a)))
                first_item = .false.; prev_string = .false.
            else
                if (first_item .or. .not. prev_string) call put(' ')
                call put(getc(a))
                first_item = .false.; prev_string = .true.
            end if
        case default
            call print_array(a)
        end select
    end subroutine print_op

    !> The array operations (op codes OP_ADIM to 199): element
    !> loops and access, allocation, sections, array intrinsics done natively,
    !> array constructors, and binding dummy arrays to actual arguments. Each
    !> case says what its operands are.
    subroutine array_op(op, d, a, b, c, k)
        !GCC$ ATTRIBUTES NOINLINE :: array_op
        integer, intent(in) :: op, d, a, b, c, k
        integer(i8) :: x, y, i
        select case (op)
        ! ---------------------------------------------------- array elements
        case (OP_ALOOP_INIT)
            ! d = index slot, a = array giving the count, b = count slot, c = exit target
            if (.not. arrs(a)%alloc) call not_allocated(a)
            ib(d) = 0; idf(d) = .true.
            ib(b) = arrs(a)%n; idf(b) = .true.
            if (arrs(a)%n == 0) then
                pc = c - 1
            else if (arrs(a)%n >= VEC_MIN) then
                if (vector_loop(pc, d, b, c, arrs(a)%n)) pc = c - 1
            end if
        case (OP_ALOOP_NEXT)
            ! d = body target, a = index slot, b = count slot
            ib(a) = ib(a) + 1
            if (ib(a) < ib(b)) pc = d - 1
        case (OP_ALOAD)
            ! d = destination slot, a = array, b = index slot
            i = ib(b) + 1
            if (i <= 0 .or. i >= VIEW_ROW) then
                ! (A component of the target of a view.)
                call view_load(d, a, i)
            else
                if (arrs(a)%tracked) then
                    if (arrs(a)%ndef < arrs(a)%n) then
                        if (.not. arrs(a)%def(i)) call undefined_element(a, i - 1)
                    end if
                end if
                select case (arrs(a)%bank)
                case (BANK_INT); ib(d) = arrs(a)%iv(i); idf(d) = .true.
                case (BANK_REAL); rb(d) = arrs(a)%rv(i); rdf(d) = .true.
                case (BANK_COMPLEX); zb(d) = arrs(a)%zv(i); zdf(d) = .true.
                case (BANK_CHAR); cb(d)%s = arrs(a)%sv(i)%s; cdf(d) = .true.
                case default; lb(d) = arrs(a)%lv(i); ldf(d) = .true.
                end select
            end if
        case (OP_ASTORE)
            ! a = array, b = index slot, c = value slot
            i = ib(b) + 1
            if (i <= 0 .or. i >= VIEW_ROW) then
                call view_store(a, i, c)
            else
                select case (arrs(a)%bank)
                case (BANK_INT); arrs(a)%iv(i) = geti(c)
                case (BANK_REAL); arrs(a)%rv(i) = getr(c)
                case (BANK_COMPLEX); arrs(a)%zv(i) = getz(c)
                case (BANK_CHAR); arrs(a)%sv(i)%s = fit(getc(c), arrs(a)%clen)
                case default; arrs(a)%lv(i) = getl(c)
                end select
                if (arrs(a)%tracked) call mark_defined(a, i)
            end if
        case (OP_ALOADX)
            ! d = slot, a = array, b = index slot: copy the element and whether
            ! it is defined
            i = ib(b) + 1
            if (i <= 0 .or. i >= VIEW_ROW) then
                call view_load(d, a, i)
            else
                call load_with_def(d, a, i)
            end if
        case (OP_ASTOREX)
            ! a = array, b = index slot, c = slot: store the value and whether it is defined
            i = ib(b) + 1
            if (i <= 0 .or. i >= VIEW_ROW) then
                call view_store(a, i, c)
            else
                call store_with_def(a, i, c)
            end if
        case (OP_SUBSCRIPT)
            ! d = index slot, a = array, b = subscript slot, c = dimension
            x = geti(b)
            if (c == 1) then
                ! (The row of a view in a CLASS(*) value, ANY_SHIFT + h: the
                ! view's handle h.)
                if (x >= VIEW_ROW) then
                    if (heap_col(a)) x = x - ANY_SHIFT
                end if
                if (.not. arrs(a)%alloc .and. .not. (x < 0 .and. heap_col(a))) call not_allocated(a)
            end if
            y = x - arrs(a)%lo(c)
            if (y < 0 .or. y >= arrs(a)%ext(c)) then
                ! (A view's handle, -v, for a column of rank 1: index -v.)
                if (x < 0 .and. arrs(a)%rank == 1 .and. heap_col(a)) then
                    y = x - 1
                else
                    call out_of_bounds(a, c, x)
                end if
            end if
            if (c == 1) then
                ib(d) = y
            else
                ib(d) = ib(d) + y*arrs(a)%mult(c)
                ! (Past the elements of an assumed-size dummy whose last
                ! column is partial.)
                if (ib(d) >= arrs(a)%n) call past_last(a, c, x)
            end if
            idf(d) = .true.

        ! ---------------------------------------------------- array storage
        case (OP_ADIM)
            ! a = dimension, b = lower bound slot, c = upper bound slot
            pend_lo(a) = geti(b)
            pend_hi(a) = geti(c)
        case (OP_ALLOC)
            ! a = array, b = STAT= slot or 0
            if (arrs(a)%alloc) then
                if (b == 0) call fail(trim(merge('variable', 'array   ', prog%arrays(a)%is_scalar))//' "'// &
                                      aname(a)//'" is already allocated')
                call seti(b, 5014_i8)
            else
                ! (Storage that EQUIVALENCE shares is not tracked: its views
                ! keep no common count of defined elements.)
                call arr_allocate(a, pend_lo, max(pend_hi - pend_lo + 1, 0_i8), .not. prog%arrays(a)%untracked, b)
            end if
        case (OP_DEALLOC)
            ! a = array, b = STAT= slot or 0
            if (.not. arrs(a)%alloc) then
                if (b == 0) call not_allocated(a)
                call seti(b, 1_i8)
            else
                call arr_free(a)
                if (b /= 0) call seti(b, 0_i8)
            end if
        case (OP_ALLOCATED)
            ! d = ALLOCATED(a), a an array
            call setl(d, arrs(a)%alloc)
        case (OP_SHAPE_LIKE)
            ! d = temporary, a = array whose shape it takes (lower bounds 1);
            ! k = 1: d keeps which elements are defined
            if (.not. arrs(a)%alloc) call not_allocated(a)
            call arr_allocate(d, spread(1_i8, dim=1, ncopies=MAX_RANK), arrs(a)%ext, k == 1)
        case (OP_REALLOC_LIKE)
            ! d = allocatable variable, a = value; k = 1 to take the value's lower bounds
            if (.not. arrs(a)%alloc) call not_allocated(a)
            if (d /= a) then
                if (.not. arrs(d)%alloc) then
                    call realloc_like(d, a, k == 1)
                else if (any(arrs(d)%ext(1:arrs(d)%rank) /= arrs(a)%ext(1:arrs(a)%rank))) then
                    call realloc_like(d, a, k == 1)
                end if
                ! (A deferred-length CHARACTER variable takes the value's
                ! length, which a zero-size one keeps here.)
                if (arrs(d)%bank == BANK_CHAR .and. arrs(d)%clen < 0) arrs(d)%zlen = element_len(a)
            end if
        case (OP_CONFORM)
            ! Fail unless arrays a and b have the same shape
            call conform(a, b)
        case (OP_AFILL)
            ! Every element of array a = the scalar in slot b
            call fill(a, b)
        case (OP_ACOPY)
            ! d = temporary, a = array
            if (.not. arrs(a)%alloc) call not_allocated(a)
            call require_defined(a)
            call arr_allocate(d, spread(1_i8, dim=1, ncopies=MAX_RANK), arrs(a)%ext, .false.)
            call copy_elements(a, d)

        ! ---------------------------------------------------- sections
        case (OP_SEC_BEGIN)
            if (.not. arrs(a)%alloc) call not_allocated(a)
            sec_arr = a
        case (OP_SEC_SCALAR)
            ! a = dimension, b = subscript slot
            x = geti(b)
            if (x < arrs(sec_arr)%lo(a) .or. x >= arrs(sec_arr)%lo(a) + arrs(sec_arr)%ext(a)) &
                call out_of_bounds(sec_arr, a, x)
            sec_kind(a) = 1; sec_first(a) = x; sec_step(a) = 0; sec_cnt(a) = 1
            call sec_partial(a)
        case (OP_SEC_RANGE)
            ! a = dimension, b/c/d = lower, upper, stride slots (0 = default)
            call sec_range(a, b, c, d)
        case (OP_SEC_VECTOR)
            ! a = dimension, b = INTEGER array of subscripts
            call sec_vector(a, b)
        case (OP_SEC_GET)
            ! New array d = the current section (OP_SEC_BEGIN ...)
            call sec_get(d)
        case (OP_SEC_SET)
            ! The current section = array a, or the scalar in slot b (a = 0);
            ! c = 1: CHARACTER values take the length of the elements they replace
            ! (a deferred-length array); k = 1: each element of a takes its defined
            ! flag with it (a copy, which may be partly undefined)
            call sec_set(a, b, c == 1, k == 1)
        case (OP_SEC_GETX)
            ! As OP_SEC_GET, keeping which elements are defined (for arguments);
            ! k = 1 (for a TARGET dummy): d shares the section's storage instead
            ! when it is contiguous
            if (k == 1 .and. sec_contiguous()) then
                if (arrs(d)%alloc) call arr_free(d)
                call pointer_op(OP_PASSOC_SEC, d, 0, 0, 0, 0)
            else
                call sec_getx(d)
            end if
        case (OP_SEC_SETX)
            ! The current section = array a, with its defined flags (arguments back)
            call sec_setx(a)
        case (OP_SEC_OFFSETS)
            ! d = offsets, a = values (array constructors), b = value array or
            ! 0 for the scalar in slot c: see OP_SEC_OFFSETS
            call sec_offsets(d, a, b, c)
        case (OP_SEC_SHAPE)
            ! (a: a whole component of an element, whose array's lower
            ! bounds, of its first dimensions, are the component's.)
            if (a /= 0) then
                call arr_allocate(d, arrs(a)%lo, sec_shape(), .false.)
            else
                call arr_allocate(d, spread(1_i8, dim=1, ncopies=MAX_RANK), sec_shape(), .false.)
            end if

        ! ---------------------------------------------------- array intrinsics
        case (OP_SIZE)
            ! d = result, a = array, b = DIM slot or 0
            if (.not. arrs(a)%alloc) call not_allocated(a)
            if (b == 0) then
                x = arrs(a)%n
            else
                x = arrs(a)%ext(dim_arg(a, b))
            end if
            if (x > MAX4) call fail('the SIZE of the array does not fit in INTEGER(4)')
            call seti(d, x)
        case (OP_LBOUND, OP_UBOUND)
            ! d = LBOUND or UBOUND(a, DIM) with DIM in slot b
            if (.not. arrs(a)%alloc) call not_allocated(a)
            call seti(d, bound(a, dim_arg(a, b), op == OP_UBOUND))
        case (OP_BOUNDS_ARRAY)
            ! d = LBOUND, UBOUND or SHAPE (c = B_ code) of a, as an array
            call bounds_array(d, a, c)
        case (OP_LIN_TO_SUB)
            ! Array d = the subscripts of the linear index in slot a of array b
            call lin_to_sub(d, a, b)
        case (OP_REDUCE_DIM)
            ! d = reduction c (an R_ code: SUM, MAXVAL, ...) of array a along the
            ! dimension in slot b
            call reduce_dim(d, a, b, c)
        case (OP_MATMUL)
            ! d = MATMUL(a, b); c: bit 0 (1) or 1 (2) set when a or b is
            ! TRANSPOSE of a variable, given as is (see matmul_op)
            call matmul_op(d, a, b, c)
        case (OP_TRANSPOSE)
            ! d = TRANSPOSE(a)
            call transpose_op(d, a)
        case (OP_RESHAPE)
            ! d = RESHAPE(a, SHAPE b, PAD c, ORDER k), arrays (c, k 0 when absent)
            call reshape_op(d, a, b, c, k)
        case (OP_ACON_BEGIN)
            ! Start array constructor d (empty)
            call acon_begin(d)
        case (OP_ACON_PUSH)
            ! Add the scalar in slot a to array constructor d
            call acon_push(d, a)
        case (OP_ACON_APPEND)
            ! Add the elements of array a to array constructor d
            call acon_append(d, a)
        case (OP_ACON_END)
            ! Array constructor d is complete: its extent is its count
            arrs(d)%ext(1) = arrs(d)%n
        case (OP_AFREE)
            ! a = local array of a function, made unallocated on entry
            if (arrs(a)%alloc) call arr_free(a)
        case (OP_BIND)
            ! Dummy array d shares the storage of actual argument array a
            call bind(d, a)
        case (OP_TAKE)
            ! Temporary d takes over the storage of array result a (k = 1: its
            ! elements may be undefined, as a POINTER result's)
            call take(d, a, k == 1)
        case (OP_ACON_PAD)
            ! PACK with VECTOR a: d padded with the rest of a's elements
            call acon_pad(d, a)
        case (OP_SPREAD)
            ! d = SPREAD(a, DIM in slot b, NCOPIES in slot c)
            call spread_op(d, a, b, c)
        case (OP_CSHIFT, OP_EOSHIFT)
            ! d = CSHIFT or EOSHIFT(a, SHIFT slot b, DIM slot c, BOUNDARY slot k);
            ! array SHIFT and BOUNDARY from OP_SHIFT_OPTS
            call shift_op(op, d, a, b, c, k)
        case (OP_AUNDEF)
            ! a = INTENT(OUT) dummy array: every element becomes undefined; c = 1:
            ! a local array, which -finit-... may fill instead
            if (.not. arrs(a)%alloc) call not_allocated(a)
            if (c == 1 .and. finit_bank(arrs(a)%bank)) then
                call finit_fill(a)
            else
                call all_undefined(a)
            end if
        case (OP_UNBIND)
            ! After a call: actual a takes back what dummy d (bound by OP_BIND)
            ! defined
            call unbind(d, a)
        case default
            call fail('internal error: unknown array opcode '//int_str(int(op, kind=i8)))
        end select
    end subroutine array_op

    ! ------------------------------------------------------------ output record
    subroutine put(s)
        character(*), intent(in) :: s
        character(:), allocatable :: tmp
        integer :: need
        need = rlen + len(s)
        if (need > len(rec)) then
            allocate (character(max(2*len(rec), need)) :: tmp)
            tmp(1:rlen) = rec(1:rlen)
            call move_alloc(tmp, rec)
        end if
        rec(rlen + 1:need) = s
        rlen = need
    end subroutine put

    subroutine print_array(a)
        integer, intent(in) :: a
        integer(i8) :: i
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call require_defined(a)
        do i = 1, arrs(a)%n
            select case (arrs(a)%bank)
            case (BANK_INT); call put(' '//ld_integer(arrs(a)%iv(i), arrs(a)%kind))
            case (BANK_REAL); call put(' '//ld_real(arrs(a)%rv(i), arrs(a)%kind))
            case (BANK_COMPLEX)
                if (arrs(a)%kind == 16) then
                    call put(' '//ld_real16(transfer(arrs(a)%zv(i), 0.0_qp)))
                else
                    call put(' '//ld_complex(arrs(a)%zv(i), arrs(a)%kind))
                end if
            case (BANK_CHAR)
                if (arrs(a)%kind == 16) then
                    ! (COMPLEX(16): its bytes.)
                    call put(' '//ld_complex16(transfer(arrs(a)%sv(i)%s, (0.0_qp, 0.0_qp))))
                    first_item = .false.
                    prev_string = .false.
                    cycle
                end if
                if (cur_delim /= 'NONE') then
                    call put(' '//delimited(arrs(a)%sv(i)%s))
                    first_item = .false.
                    prev_string = .false.
                    cycle
                end if
                ! Adjacent character items are written without a blank between them.
                if (first_item .or. .not. prev_string) call put(' ')
                call put(arrs(a)%sv(i)%s)
                first_item = .false.
                prev_string = .true.
                cycle
            case default; call put(' '//ld_logical(arrs(a)%lv(i)))
            end select
            first_item = .false.
            prev_string = .false.
        end do
    end subroutine print_array

    ! ------------------------------------------------------------ array storage
    !> Create the array table. Static arrays get storage and initial values; in
    !> constant mode only those with initial values (or being initialized) do.
    subroutine init_arrays(const_eval)
        !GCC$ ATTRIBUTES NOINLINE :: init_arrays
        logical, intent(in) :: const_eval
        integer :: id
        if (allocated(arrs)) then
            do id = 1, size(arrs)
                if (arrs(id)%alloc) call arr_free(id)
            end do
            deallocate (arrs)
        end if
        allocate (arrs(prog%narr))
        if (allocated(heap_col)) deallocate (heap_col)
        allocate (heap_col(prog%narr))
        heap_col = .false.
        if (allocated(prog%hier)) then
            do id = 1, size(prog%hier)
                if (allocated(prog%hier(id)%v)) heap_col(prog%hier(id)%v) = .true.
            end do
        end if
        nviews = 0
        if (allocated(view_hash)) deallocate (view_hash)
        do id = 1, prog%narr
            arrs(id)%bank = prog%arrays(id)%bank
            arrs(id)%kind = prog%arrays(id)%kind
            arrs(id)%rank = prog%arrays(id)%rank
            arrs(id)%clen = prog%arrays(id)%clen
            ! (COMPLEX(16): CHARACTER elements of its 32 bytes, however declared.)
            if (arrs(id)%bank == BANK_CHAR .and. arrs(id)%kind == 16) arrs(id)%clen = 32
            if (.not. prog%arrays(id)%is_static) cycle
            if (const_eval .and. .not. prog%arrays(id)%has_init) cycle
            call arr_allocate(id, prog%arrays(id)%lo, prog%arrays(id)%ext, .not. prog%arrays(id)%untracked)
            if (prog%arrays(id)%untracked .and. arrs(id)%n > 0) then
                ! (Not tracked, so zero, as static storage starts on most hosts.)
                select case (arrs(id)%bank)
                case (BANK_INT); arrs(id)%iv(1:arrs(id)%n) = 0
                case (BANK_REAL); arrs(id)%rv(1:arrs(id)%n) = 0
                case (BANK_COMPLEX); arrs(id)%zv(1:arrs(id)%n) = 0
                case (BANK_LOGICAL); arrs(id)%lv(1:arrs(id)%n) = .false.
                end select
            end if
            if (prog%arrays(id)%finit) then
                if (finit_bank(arrs(id)%bank)) call finit_fill(id)
            end if
            select case (arrs(id)%bank)
            case (BANK_INT)
                if (allocated(prog%arrays(id)%iv)) then
                    arrs(id)%iv(1:arrs(id)%n) = prog%arrays(id)%iv
                    call mark_all_defined(id)
                end if
            case (BANK_REAL)
                if (allocated(prog%arrays(id)%rv)) then
                    arrs(id)%rv(1:arrs(id)%n) = prog%arrays(id)%rv
                    call mark_all_defined(id)
                end if
            case (BANK_COMPLEX)
                if (allocated(prog%arrays(id)%zv)) then
                    arrs(id)%zv(1:arrs(id)%n) = prog%arrays(id)%zv
                    call mark_all_defined(id)
                end if
            case (BANK_CHAR)
                if (allocated(prog%arrays(id)%sv)) then
                    arrs(id)%sv(1:arrs(id)%n) = prog%arrays(id)%sv
                    call mark_all_defined(id)
                end if
            case default
                if (allocated(prog%arrays(id)%lv)) then
                    arrs(id)%lv(1:arrs(id)%n) = prog%arrays(id)%lv
                    call mark_all_defined(id)
                end if
            end select
        end do
    end subroutine init_arrays

    !> Give array id the bounds lo and extents ext (its rank is fixed). Storage
    !> is reused when large enough. stat_slot /= 0 receives the status instead
    !> of an allocation failure stopping the program.
    subroutine arr_allocate(id, lo, ext, tracked, stat_slot)
        integer, intent(in) :: id
        integer(i8), intent(in) :: lo(:), ext(:)
        logical, intent(in) :: tracked
        integer, intent(in), optional :: stat_slot
        integer(i8) :: n
        integer :: r, dm, ios
        r = arrs(id)%rank
        arrs(id)%strided = .false.
        n = 1
        do dm = 1, r
            if (ext(dm) > 0) then
                if (n > huge(n)/ext(dm)) call fail('array "'//aname(id)//'" is too large')
            end if
            arrs(id)%mult(dm) = n
            n = n*ext(dm)
        end do
        arrs(id)%lo(1:r) = lo(1:r)
        arrs(id)%ext(1:r) = ext(1:r)
        arrs(id)%n = n
        ios = 0
        if (.not. arrs(id)%owner) then
            ! Was sharing another array's storage; get storage of its own.
            nullify (arrs(id)%iv, arrs(id)%rv, arrs(id)%lv, arrs(id)%sv, arrs(id)%zv, arrs(id)%def)
            arrs(id)%owner = .true.
        end if
        select case (arrs(id)%bank)
        case (BANK_COMPLEX)
            if (associated(arrs(id)%zv)) then
                if (size(arrs(id)%zv, kind=i8) < n) deallocate (arrs(id)%zv)
            end if
            if (.not. associated(arrs(id)%zv)) allocate (arrs(id)%zv(max(n, 1_i8)), stat=ios)
        case (BANK_CHAR)
            if (associated(arrs(id)%sv)) then
                if (size(arrs(id)%sv, kind=i8) < n) deallocate (arrs(id)%sv)
            end if
            if (.not. associated(arrs(id)%sv)) allocate (arrs(id)%sv(max(n, 1_i8)), stat=ios)
            if (ios == 0) call blank_elements(id, n)
        case (BANK_INT)
            if (associated(arrs(id)%iv)) then
                if (size(arrs(id)%iv, kind=i8) < n) deallocate (arrs(id)%iv)
            end if
            if (.not. associated(arrs(id)%iv)) allocate (arrs(id)%iv(max(n, 1_i8)), stat=ios)
        case (BANK_REAL)
            if (associated(arrs(id)%rv)) then
                if (size(arrs(id)%rv, kind=i8) < n) deallocate (arrs(id)%rv)
            end if
            if (.not. associated(arrs(id)%rv)) allocate (arrs(id)%rv(max(n, 1_i8)), stat=ios)
        case default
            if (associated(arrs(id)%lv)) then
                if (size(arrs(id)%lv, kind=i8) < n) deallocate (arrs(id)%lv)
            end if
            if (.not. associated(arrs(id)%lv)) allocate (arrs(id)%lv(max(n, 1_i8)), stat=ios)
        end select
        if (associated(arrs(id)%def)) deallocate (arrs(id)%def)
        if (ios == 0 .and. tracked .and. n > 0) then
            allocate (arrs(id)%def(n), stat=ios)
            if (ios == 0) arrs(id)%def = .false.
        end if
        if (ios /= 0) then
            arrs(id)%n = 0
            if (present(stat_slot)) then
                if (stat_slot /= 0) then
                    call seti(stat_slot, 2_i8)
                    return
                end if
            end if
            call fail('cannot allocate array "'//aname(id)//'": not enough memory')
        end if
        arrs(id)%tracked = tracked
        arrs(id)%ndef = merge(0_i8, n, tracked)
        arrs(id)%alloc = .true.
        if (present(stat_slot)) then
            if (stat_slot /= 0) call seti(stat_slot, 0_i8)
        end if
    end subroutine arr_allocate

    !> Dummy array d shares the storage of actual argument a. Its lower bounds
    !> are those declared for the dummy (1 unless given, as in x(0:)).
    subroutine bind(d, a)
        integer, intent(in) :: d, a
        integer :: r
        if (.not. arrs(a)%alloc) call not_allocated(a)
        if (arrs(d)%alloc) call arr_free(d)
        ! An assumed-rank dummy takes the rank of its actual argument.
        if (prog%arrays(d)%assumed_rank) arrs(d)%rank = arrs(a)%rank
        r = arrs(d)%rank
        if (prog%arrays(d)%any_type) then
            arrs(d)%bank = arrs(a)%bank
            arrs(d)%kind = arrs(a)%kind
            arrs(d)%dyn_dt = arrs(a)%dyn_dt
        end if
        arrs(d)%iv => arrs(a)%iv
        arrs(d)%rv => arrs(a)%rv
        arrs(d)%lv => arrs(a)%lv
        arrs(d)%sv => arrs(a)%sv
        arrs(d)%zv => arrs(a)%zv
        arrs(d)%clen = arrs(a)%clen
        arrs(d)%def => arrs(a)%def
        arrs(d)%owner = .false.
        arrs(d)%tracked = arrs(a)%tracked
        arrs(d)%n = arrs(a)%n
        arrs(d)%ndef = arrs(a)%ndef
        arrs(d)%ext(1:r) = arrs(a)%ext(1:r)
        arrs(d)%mult(1:r) = arrs(a)%mult(1:r)
        arrs(d)%lo(1:r) = prog%arrays(d)%lo(1:r)
        if (prog%arrays(d)%keep_bounds) arrs(d)%lo(1:r) = arrs(a)%lo(1:r)
        arrs(d)%alloc = .true.
        arrs(d)%strided = arrs(a)%strided
        arrs(d)%mstride(1:r) = arrs(a)%mstride(1:r)
        if (arrs(a)%rank == 0 .and. r == 1) then
            ! A one-element view of a scalar (RANK (0) of SELECT RANK).
            arrs(d)%ext(1) = 1
            arrs(d)%mult(1) = 1
            arrs(d)%mstride(1) = 1
            arrs(d)%lo(1) = 1
        end if
    end subroutine bind

    ! ------------------------------------------------------------ boxes
    !> Window d shows the box of element i of array a (unallocated when the
    !> element has none). It shares the box's storage, as a bound dummy does.
    subroutine box_bind(d, a, i)
        integer, intent(in) :: d, a
        integer(i8), intent(in) :: i
        integer :: b
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call window_release(d)
        b = int(arrs(a)%iv(i))
        arrs(d)%box = b
        if (b == 0) return
        call share(arrs(d), boxes(b))
        arrs(d)%ver = boxes(b)%ver
    end subroutine box_bind

    !> Window d back to its box: kept if it changed (allocated, deallocated,
    !> reallocated or newly defined elements) and no other window wrote the
    !> box since d was bound.
    subroutine box_unbind(d, a, i)
        integer, intent(in) :: d, a
        integer(i8), intent(in) :: i
        integer :: b
        logical :: changed
        b = int(arrs(a)%iv(i))
        if (b /= arrs(d)%box) then
            ! The element was given another box meanwhile: keep that.
            call window_release(d)
            return
        end if
        if (b == 0) then
            changed = arrs(d)%alloc
        else
            changed = .not. arrs(d)%alloc .or. arrs(d)%owner .or. arrs(d)%n /= boxes(b)%n .or. &
                      arrs(d)%ndef /= boxes(b)%ndef
            if (changed .and. boxes(b)%ver /= arrs(d)%ver) changed = .false.
        end if
        if (.not. changed) then
            call window_release(d)
            return
        end if
        if (.not. arrs(d)%alloc) then
            call box_release(b)
            arrs(a)%iv(i) = 0
            call window_release(d)
            return
        end if
        if (b == 0) then
            b = box_new()
            arrs(a)%iv(i) = b
            if (arrs(a)%tracked) call mark_defined(a, i)
        else if (arrs(d)%owner .and. boxes(b)%owner) then
            ! New storage: the box's old storage goes (unless it was moved
            ! out of the box, by MOVE_ALLOC or to an ALLOCATABLE dummy).
            call storage_free(boxes(b))
        end if
        call share(boxes(b), arrs(d))
        boxes(b)%owner = .true.
        boxes(b)%ver = boxes(b)%ver + 1
        ! The box owns the storage now; the window lets go of it.
        arrs(d)%owner = .false.
        call window_release(d)
    end subroutine box_unbind

    !> Array d becomes a deep copy of the boxes of array a, of its shape.
    subroutine box_copy(d, a)
        integer, intent(in) :: d, a
        integer(i8) :: i
        integer :: own, c
        own = prog%arrays(d)%own_root
        if (.not. arrs(a)%alloc) call not_allocated(a)
        if (arrs(d)%alloc) then
            do i = 1, arrs(d)%n
                if (arrs(d)%iv(i) == 0) cycle
                call owned_box_free(int(arrs(d)%iv(i)), own)
                call box_release(int(arrs(d)%iv(i)))
            end do
        end if
        call assign_alloc(d, a)
        do i = 1, arrs(d)%n
            if (arrs(a)%iv(i) == 0) cycle
            ! (In two steps: the copy may reallocate arrs.)
            c = owned_box_clone(int(arrs(a)%iv(i)), own)
            arrs(d)%iv(i) = c
        end do
    end subroutine box_copy

    !> A copy of box b; of handles of objects of root type own (an ALLOCATABLE
    !> array component of a type's own type), with a copy of each object.
    recursive integer function owned_box_clone(b, own) result(c)
        integer, intent(in) :: b, own
        integer(i8) :: e, h
        c = box_clone(b)
        if (own == 0) return
        if (.not. associated(boxes(c)%iv)) return
        do e = 1, size(boxes(c)%iv, kind=i8)
            if (boxes(c)%iv(e) <= 0) cycle
            ! (In two steps: the copy may reallocate boxes.)
            h = object_clone(own, boxes(c)%iv(e))
            boxes(c)%iv(e) = h
        end do
    end function owned_box_clone

    !> The objects whose handles box b holds freed, when it holds handles of
    !> objects of root type own (an ALLOCATABLE array component of a type's
    !> own type), with what they own.
    recursive subroutine owned_box_free(b, own)
        integer, intent(in) :: b, own
        integer(i8) :: e, k
        if (own == 0) return
        if (.not. associated(boxes(b)%iv) .or. .not. boxes(b)%alloc) return
        do e = 1, size(boxes(b)%iv, kind=i8)
            k = boxes(b)%iv(e)
            if (k <= 0) cycle
            boxes(b)%iv(e) = 0
            call release_row_boxes(own, k)
            call push_free(own, k)
        end do
    end subroutine owned_box_free

    !> Every box of array a released: each element's component unallocated.
    subroutine box_clear(a)
        integer, intent(in) :: a
        integer(i8) :: i
        if (.not. arrs(a)%alloc) return
        do i = 1, arrs(a)%n
            if (arrs(a)%iv(i) /= 0) call owned_box_free(int(arrs(a)%iv(i)), prog%arrays(a)%own_root)
            if (arrs(a)%iv(i) /= 0) call box_release(int(arrs(a)%iv(i)))
            arrs(a)%iv(i) = 0
            if (arrs(a)%tracked) call mark_defined(a, i)
        end do
    end subroutine box_clear

    integer function box_clone(b) result(c)
        integer, intent(in) :: b
        c = box_new()
        call share(boxes(c), boxes(b))
        boxes(c)%iv => null(); boxes(c)%rv => null(); boxes(c)%lv => null()
        boxes(c)%sv => null(); boxes(c)%zv => null(); boxes(c)%def => null()
        select case (boxes(b)%bank)
        case (BANK_INT); allocate (boxes(c)%iv(size(boxes(b)%iv))); boxes(c)%iv = boxes(b)%iv
        case (BANK_REAL); allocate (boxes(c)%rv(size(boxes(b)%rv))); boxes(c)%rv = boxes(b)%rv
        case (BANK_COMPLEX); allocate (boxes(c)%zv(size(boxes(b)%zv))); boxes(c)%zv = boxes(b)%zv
        case (BANK_CHAR); allocate (boxes(c)%sv(size(boxes(b)%sv))); boxes(c)%sv = boxes(b)%sv
        case default; allocate (boxes(c)%lv(size(boxes(b)%lv))); boxes(c)%lv = boxes(b)%lv
        end select
        if (associated(boxes(b)%def)) then
            allocate (boxes(c)%def(size(boxes(b)%def)))
            boxes(c)%def = boxes(b)%def
        end if
        boxes(c)%owner = .true.
        boxes(c)%ver = 0
    end function box_clone

    integer function box_new() result(b)
        type(arr_t), allocatable :: tmp(:)
        if (nbox_free > 0) then
            b = box_free(nbox_free)
            nbox_free = nbox_free - 1
            return
        end if
        if (.not. allocated(boxes)) allocate (boxes(64))
        if (nbox == size(boxes)) then
            allocate (tmp(2*nbox))
            tmp(1:nbox) = boxes(1:nbox)
            call move_alloc(tmp, boxes)
        end if
        nbox = nbox + 1
        b = nbox
    end function box_new

    subroutine box_release(b)
        integer, intent(in) :: b
        integer, allocatable :: tmp(:)
        if (boxes(b)%owner) call storage_free(boxes(b))
        boxes(b)%alloc = .false.
        boxes(b)%ver = boxes(b)%ver + 1
        ! (Reused for any component: its type and rank come from the next
        ! array written to it, see share.)
        boxes(b)%bank = 0
        boxes(b)%kind = 0
        boxes(b)%rank = 0
        boxes(b)%clen = 0
        if (.not. allocated(box_free)) allocate (box_free(64))
        if (nbox_free == size(box_free)) then
            allocate (tmp(2*nbox_free))
            tmp(1:nbox_free) = box_free(1:nbox_free)
            call move_alloc(tmp, box_free)
        end if
        nbox_free = nbox_free + 1
        box_free(nbox_free) = b
    end subroutine box_release

    !> x takes the shape and storage of y (not its bank, kind or rank).
    subroutine share(x, y)
        type(arr_t), intent(inout) :: x
        type(arr_t), intent(in) :: y
        integer :: r
        r = y%rank
        x%iv => y%iv; x%rv => y%rv; x%lv => y%lv; x%sv => y%sv; x%zv => y%zv
        x%def => y%def
        x%clen = y%clen
        x%tracked = y%tracked
        x%n = y%n
        x%ndef = y%ndef
        x%lo(1:r) = y%lo(1:r)
        x%ext(1:r) = y%ext(1:r)
        x%mult(1:r) = y%mult(1:r)
        x%alloc = y%alloc
        x%owner = .false.
        if (x%bank == 0) then
            x%bank = y%bank
            x%kind = y%kind
            x%rank = y%rank
        end if
    end subroutine share

    subroutine storage_free(x)
        type(arr_t), intent(inout) :: x
        if (associated(x%iv)) deallocate (x%iv)
        if (associated(x%rv)) deallocate (x%rv)
        if (associated(x%lv)) deallocate (x%lv)
        if (associated(x%sv)) deallocate (x%sv)
        if (associated(x%zv)) deallocate (x%zv)
        if (associated(x%def)) deallocate (x%def)
        x%alloc = .false.
    end subroutine storage_free

    !> A window lets go of what it shows (its own storage, if it made some,
    !> having been written back, is not its to free).
    subroutine window_release(d)
        integer, intent(in) :: d
        if (arrs(d)%owner .and. arrs(d)%alloc) call storage_free(arrs(d))
        arrs(d)%iv => null(); arrs(d)%rv => null(); arrs(d)%lv => null()
        arrs(d)%sv => null(); arrs(d)%zv => null(); arrs(d)%def => null()
        arrs(d)%alloc = .false.
        arrs(d)%owner = .true.
        arrs(d)%n = 0
        arrs(d)%ndef = 0
        arrs(d)%box = 0
    end subroutine window_release

    !> Temporary d takes over the storage of array result a, which must be
    !> completely defined.
    subroutine take(d, a, keep_def)
        integer, intent(in) :: d, a
        ! (A POINTER result: its elements' record of being defined is kept.)
        logical, intent(in), optional :: keep_def
        integer :: r
        logical :: keep
        logical, pointer, contiguous :: def(:)
        integer(i8) :: ndef
        logical :: tracked
        keep = .false.
        if (present(keep_def)) keep = keep_def
        if (.not. arrs(a)%alloc) then
            if (.not. keep) call fail('the result "'//aname(a)//'" of the function is not allocated')
            ! (A disassociated POINTER result.)
            if (arrs(d)%alloc) call arr_free(d)
            return
        end if
        if (.not. keep) call require_defined(a)
        def => arrs(a)%def
        ndef = arrs(a)%ndef
        tracked = arrs(a)%tracked
        if (arrs(d)%alloc) call arr_free(d)
        if (associated(arrs(d)%iv) .and. arrs(d)%owner) deallocate (arrs(d)%iv)
        if (associated(arrs(d)%rv) .and. arrs(d)%owner) deallocate (arrs(d)%rv)
        if (associated(arrs(d)%lv) .and. arrs(d)%owner) deallocate (arrs(d)%lv)
        if (associated(arrs(d)%sv) .and. arrs(d)%owner) deallocate (arrs(d)%sv)
        if (associated(arrs(d)%zv) .and. arrs(d)%owner) deallocate (arrs(d)%zv)
        r = arrs(a)%rank
        arrs(d)%iv => arrs(a)%iv
        arrs(d)%rv => arrs(a)%rv
        arrs(d)%lv => arrs(a)%lv
        arrs(d)%sv => arrs(a)%sv
        arrs(d)%zv => arrs(a)%zv
        arrs(d)%clen = arrs(a)%clen
        nullify (arrs(d)%def)
        arrs(d)%owner = arrs(a)%owner
        arrs(d)%tracked = .false.
        arrs(d)%n = arrs(a)%n
        arrs(d)%ndef = arrs(a)%n
        if (keep .and. tracked) then
            arrs(d)%def => def
            arrs(d)%ndef = ndef
            arrs(d)%tracked = .true.
        end if
        arrs(d)%ext(1:r) = arrs(a)%ext(1:r)
        arrs(d)%mult(1:r) = arrs(a)%mult(1:r)
        ! (A POINTER result has the bounds of its target, p(0:) => x say.)
        if (keep) then
            arrs(d)%lo(1:r) = arrs(a)%lo(1:r)
        else
            arrs(d)%lo(1:r) = 1
        end if
        arrs(d)%alloc = .true.
        nullify (arrs(a)%iv, arrs(a)%rv, arrs(a)%lv, arrs(a)%sv, arrs(a)%zv, arrs(a)%def)
        arrs(a)%owner = .true.
        arrs(a)%alloc = .false.
        arrs(a)%n = 0
        arrs(a)%ndef = 0
    end subroutine take

    ! ------------------------------------------------------------ pointers
    !> Pointer operations on arrays: OP_PASSOC (d => a); OP_PASSOC_SLOT,
    !> OP_PASSOC_ELEM and OP_PASSOC_SEC (to other kinds of target);
    !> OP_PASSOC_TEST (ASSOCIATED); OP_PDEALLOC (DEALLOCATE of a pointer).
    !> Each case says what its operands are.
    subroutine pointer_op(op, d, a, b, c, k)
        !GCC$ ATTRIBUTES NOINLINE :: pointer_op
        integer, intent(in) :: op, d, a, b, c, k
        integer(i8) :: off, n, last, pos(MAX_RANK), ext(MAX_RANK)
        integer :: dm, r
        logical :: yes
        select case (op)
        case (OP_PASSOC)
            ! d => a (an array, or a pointer whose association d takes)
            if (d == a) return
            if (.not. arrs(a)%alloc) then
                call reset_entry(d)
                return
            end if
            call untrack(a)
            call reset_entry(d)
            arrs(d)%iv => arrs(a)%iv
            arrs(d)%rv => arrs(a)%rv
            arrs(d)%lv => arrs(a)%lv
            arrs(d)%sv => arrs(a)%sv
            arrs(d)%zv => arrs(a)%zv
            arrs(d)%clen = arrs(a)%clen
            arrs(d)%n = arrs(a)%n
            arrs(d)%ndef = arrs(a)%n
            r = arrs(d)%rank
            arrs(d)%lo(1:r) = arrs(a)%lo(1:r)
            arrs(d)%ext(1:r) = arrs(a)%ext(1:r)
            arrs(d)%mult(1:r) = arrs(a)%mult(1:r)
            arrs(d)%owner = .false.
            arrs(d)%alloc = .true.
        case (OP_PASSOC_SLOT)
            ! d => the variable in slot a of bank b
            call reset_entry(d)
            select case (b)
            case (BANK_INT); arrs(d)%iv => ib(a:a); idf(a) = .true.
            case (BANK_REAL); arrs(d)%rv => rb(a:a); rdf(a) = .true.
            case (BANK_COMPLEX); arrs(d)%zv => zb(a:a); zdf(a) = .true.
            case (BANK_CHAR); arrs(d)%sv => cb(a:a); cdf(a) = .true.
            case default; arrs(d)%lv => lb(a:a); ldf(a) = .true.
            end select
            call one_element(d)
        case (OP_PASSOC_ELEM)
            ! d => element ib(b) (0-based) of array a
            block
                integer :: ea
                ea = a
                off = geti(b) + 1
                ! (A component of the target of a view.)
                if (off <= 0 .or. off >= VIEW_ROW) call view_elem(ea, off)
                if (.not. arrs(ea)%alloc) call not_allocated(ea)
                call untrack(ea)
                call reset_entry(d)
                call slice(d, ea, off, off)
                call one_element(d)
            end block
        case (OP_PASSOC_SEC)
            ! d => the current section, which must be contiguous
            if (.not. arrs(sec_arr)%alloc) call not_allocated(sec_arr)
            n = sec_size()
            call reset_entry(d)
            if (n == 0) then
                ! Associated, with no elements (its extents those of the section).
                call untrack(sec_arr)
                call slice(d, sec_arr, 1_i8, 0_i8)
                ext = sec_shape()
                r = arrs(d)%rank
                do dm = 1, r
                    arrs(d)%lo(dm) = 1
                    arrs(d)%ext(dm) = ext(dm)
                    arrs(d)%mult(dm) = 1
                end do
                arrs(d)%n = 0
                arrs(d)%ndef = 0
                arrs(d)%alloc = .true.
                return
            end if
            do dm = 1, arrs(sec_arr)%rank
                if (sec_kind(dm) == 3) call fail('a pointer to a section with a vector subscript is not allowed')
            end do
            pos = 0
            off = sec_offset(pos) + 1
            do dm = 1, arrs(sec_arr)%rank
                pos(dm) = sec_cnt(dm) - 1
            end do
            last = sec_offset(pos) + 1
            if (last - off + 1 /= n) call fail('a pointer to a section that is not contiguous (with strides) '// &
                                               'is not supported yet')
            call untrack(sec_arr)
            call slice(d, sec_arr, off, last)
            ext = sec_shape()
            r = arrs(d)%rank
            off = n
            n = 1
            do dm = 1, r
                arrs(d)%lo(dm) = 1
                arrs(d)%ext(dm) = ext(dm)
                arrs(d)%mult(dm) = n
                n = n*ext(dm)
            end do
            ! (The section's elements, whatever the pointer's rank, which
            ! a pointer with bounds may change.)
            n = off
            arrs(d)%n = n
            arrs(d)%ndef = n
            arrs(d)%alloc = .true.
        case (OP_PASSOC_TEST)
            ! d = ASSOCIATED(pointer a, target): k = 1 an array or pointer b,
            ! 2 the slot b of bank c, 3 element ib(c) of array b
            yes = arrs(a)%alloc
            if (yes) then
                select case (k)
                case (1)
                    yes = arrs(b)%alloc .and. arrs(b)%n == arrs(a)%n .and. arrs(a)%n > 0
                    if (yes) yes = same_storage(a, b, 1_i8)
                case (2)
                    select case (c)
                    case (BANK_INT); yes = associated(arrs(a)%iv, ib(b:b))
                    case (BANK_REAL); yes = associated(arrs(a)%rv, rb(b:b))
                    case (BANK_COMPLEX); yes = associated(arrs(a)%zv, zb(b:b))
                    case (BANK_CHAR); yes = associated(arrs(a)%sv, cb(b:b))
                    case default; yes = associated(arrs(a)%lv, lb(b:b))
                    end select
                case default
                    yes = arrs(b)%alloc .and. arrs(a)%n == 1
                    if (yes) yes = same_storage(a, b, geti(c) + 1)
                end select
            end if
            call setl(d, yes)
        case (OP_PDEALLOC)
            ! DEALLOCATE of pointer a (b = STAT= slot): storage it allocated is
            ! freed; otherwise it is only disassociated.
            if (.not. arrs(a)%alloc) then
                if (b == 0) call not_allocated(a)
                call seti(b, 1_i8)
                return
            end if
            if (arrs(a)%owner) then
                call arr_free(a)
            else
                call reset_entry(a)
            end if
            if (b /= 0) call seti(b, 0_i8)
        end select
    contains
        !> Pointer d, of n elements, shares a(lo:hi) of the storage of array a.
        subroutine slice(dd, aa, lo, hi)
            integer, intent(in) :: dd, aa
            integer(i8), intent(in) :: lo, hi
            select case (arrs(aa)%bank)
            case (BANK_INT); arrs(dd)%iv => arrs(aa)%iv(lo:hi)
            case (BANK_REAL); arrs(dd)%rv => arrs(aa)%rv(lo:hi)
            case (BANK_COMPLEX); arrs(dd)%zv => arrs(aa)%zv(lo:hi)
            case (BANK_CHAR); arrs(dd)%sv => arrs(aa)%sv(lo:hi)
            case default; arrs(dd)%lv => arrs(aa)%lv(lo:hi)
            end select
            arrs(dd)%clen = arrs(aa)%clen
            arrs(dd)%owner = .false.
        end subroutine slice

        subroutine one_element(dd)
            integer, intent(in) :: dd
            arrs(dd)%n = 1
            arrs(dd)%ndef = 1
            arrs(dd)%lo(1) = 1
            arrs(dd)%ext(1) = 1
            arrs(dd)%mult(1) = 1
            arrs(dd)%owner = .false.
            arrs(dd)%alloc = .true.
        end subroutine one_element

        !> Whether pointer pa's storage starts at element first of array pb's.
        logical function same_storage(pa, pb, first) result(same)
            integer, intent(in) :: pa, pb
            integer(i8), intent(in) :: first
            integer(i8) :: m
            m = arrs(pa)%n
            select case (arrs(pa)%bank)
            case (BANK_INT); same = associated(arrs(pa)%iv, arrs(pb)%iv(first:first + m - 1))
            case (BANK_REAL); same = associated(arrs(pa)%rv, arrs(pb)%rv(first:first + m - 1))
            case (BANK_COMPLEX); same = associated(arrs(pa)%zv, arrs(pb)%zv(first:first + m - 1))
            case (BANK_CHAR); same = associated(arrs(pa)%sv, arrs(pb)%sv(first:first + m - 1))
            case default; same = associated(arrs(pa)%lv, arrs(pb)%lv(first:first + m - 1))
            end select
        end function same_storage
    end subroutine pointer_op

    !> `OP_HALLOC`: slot d gets a new object of the hierarchy of root type a, a
    !> freed one or the next (count slot b); OP_HFREE: object ib(b) is freed,
    !> with its ALLOCATABLE components.
    subroutine heap_alloc(op, d, a, b)
        !GCC$ ATTRIBUTES NOINLINE :: heap_alloc
        integer, intent(in) :: op, d, a, b
        integer(i8), allocatable :: htmp(:)
        integer(i8) :: x
        if (op == OP_HFREE) then
            if (geti(b) <= 0) return
            call release_row_boxes(a, geti(b))
            call push_free(a, geti(b))
            return
        end if
        call take_object(a, b, x)
        call seti(d, x)
        if (allocated(htmp)) continue
    end subroutine heap_alloc

    !> The boxes of object h of the hierarchy of root type a released: its
    !> ALLOCATABLE components become unallocated.
    recursive subroutine release_row_boxes(a, h)
        integer, intent(in) :: a
        integer(i8), intent(in) :: h
        integer :: c, col
        do c = 1, size(prog%hier(a)%v)
            col = prog%hier(a)%v(c)
            if (.not. prog%arrays(col)%boxes) cycle
            if (.not. arrs(col)%alloc) cycle
            if (arrs(col)%n < h) cycle
            ! (The objects it owns, freed with it.)
            if (arrs(col)%iv(h) /= 0) call owned_box_free(int(arrs(col)%iv(h)), prog%arrays(col)%own_root)
            if (arrs(col)%iv(h) /= 0) call box_release(int(arrs(col)%iv(h)))
            arrs(col)%iv(h) = 0
        end do
    end subroutine release_row_boxes

    subroutine push_free(a, h)
        integer, intent(in) :: a
        integer(i8), intent(in) :: h
        integer(i8), allocatable :: htmp(:)
        call ensure_free_lists(a)
        if (.not. allocated(free_lists(a)%h)) allocate (free_lists(a)%h(16))
        if (free_lists(a)%n == size(free_lists(a)%h)) then
            allocate (htmp(2*free_lists(a)%n))
            htmp(1:free_lists(a)%n) = free_lists(a)%h(1:free_lists(a)%n)
            call move_alloc(htmp, free_lists(a)%h)
        end if
        free_lists(a)%n = free_lists(a)%n + 1
        free_lists(a)%h(free_lists(a)%n) = h
    end subroutine push_free

    !> A freed object of root type a, or the next one (count slot b).
    subroutine take_object(a, b, h)
        integer, intent(in) :: a, b
        integer(i8), intent(out) :: h
        call ensure_free_lists(a)
        if (free_lists(a)%n > 0) then
            h = free_lists(a)%h(free_lists(a)%n)
            free_lists(a)%n = free_lists(a)%n - 1
        else
            call seti(b, geti(b) + 1)
            h = ib(b)
        end if
    end subroutine take_object

    subroutine ensure_free_lists(a)
        integer, intent(in) :: a
        type(free_t), allocatable :: tmp(:)
        integer :: i
        if (.not. allocated(free_lists)) allocate (free_lists(max(a, 8)))
        if (a > size(free_lists)) then
            allocate (tmp(2*a))
            do i = 1, size(free_lists)
                if (allocated(free_lists(i)%h)) call move_alloc(free_lists(i)%h, tmp(i)%h)
                tmp(i)%n = free_lists(i)%n
            end do
            call move_alloc(tmp, free_lists)
        end if
    end subroutine ensure_free_lists

    !> CLASS(*) values: free the object of the value in slot a, or copy it
    !> into a new object (slot d gets the new value; 0 stays 0).
    subroutine any_op(op, d, a)
        !GCC$ ATTRIBUTES NOINLINE :: any_op
        integer, intent(in) :: op, d, a
        if (op == OP_ANY_FREE) then
            call any_free(geti(a))
        else
            call seti(d, any_clone(geti(a)))
        end if
    end subroutine any_op

    !> The object of CLASS(*) value v (0: none) freed.
    subroutine any_free(v)
        integer(i8), intent(in) :: v
        if (v <= 0) return
        ! (A view's object is a variable's, not the heap's.)
        if (mod(v, ANY_SHIFT) >= VIEW_ROW) return
        call push_free(prog%type_root(v/ANY_SHIFT), mod(v, ANY_SHIFT))
    end subroutine any_free

    !> A new CLASS(*) value, of a copy of the object of value v (0 stays 0).
    integer(i8) function any_clone(v) result(nv)
        integer(i8), intent(in) :: v
        integer(i8) :: t, nh, src
        integer :: root, c, cnt
        nv = 0
        if (v <= 0) return
        t = v/ANY_SHIFT
        ! (A view's row, ANY_SHIFT + h: its handle h.)
        src = mod(v, ANY_SHIFT)
        if (src >= VIEW_ROW) src = src - ANY_SHIFT
        root = prog%type_root(t)
        cnt = prog%root_count(root)
        call take_object(root, cnt, nh)
        do c = 1, size(prog%hier(root)%v)
            call heap_grow(prog%hier(root)%v(c), ib(cnt))
        end do
        call row_copy(root, nh, src)
        nv = t*ANY_SHIFT + nh
    end function any_clone

    !> Each CLASS(*) value of array a replaced by a copy (clone), or its
    !> object freed.
    subroutine any_array_each(a, clone)
        integer, intent(in) :: a
        logical, intent(in) :: clone
        integer(i8) :: i
        if (.not. arrs(a)%alloc) return
        do i = 1, arrs(a)%n
            if (clone) then
                arrs(a)%iv(i) = any_clone(arrs(a)%iv(i))
            else
                call any_free(arrs(a)%iv(i))
            end if
        end do
    end subroutine any_array_each

    !> Array d of CLASS(*) values = array a: d's objects freed, d given a's
    !> shape (unallocated if a is), and each value's object copied.
    subroutine any_array_copy(d, a)
        integer, intent(in) :: d, a
        integer(i8) :: i
        if (d == a) return
        if (arrs(d)%alloc) then
            do i = 1, arrs(d)%n
                call any_free(arrs(d)%iv(i))
            end do
        end if
        call assign_alloc(d, a)
        do i = 1, arrs(d)%n
            arrs(d)%iv(i) = any_clone(arrs(a)%iv(i))
        end do
    end subroutine any_array_copy

    !> Object src of the hierarchy of root type a is copied into object dst:
    !> every column (each object uses only those of its type).
    recursive subroutine row_copy(a, dst, src)
        !GCC$ ATTRIBUTES NOINLINE :: row_copy
        integer, intent(in) :: a
        integer(i8), intent(in) :: dst, src
        integer :: c, col, dm, r, nown, nb
        integer(i8) :: per, d0, s0, e, h
        integer, allocatable :: owns(:, :)
        if (dst == src) return
        if (src < 0) then
            call row_from_view(a, dst, int(-src))
            return
        end if
        nown = 0
        do c = 1, size(prog%hier(a)%v)
            col = prog%hier(a)%v(c)
            if (.not. arrs(col)%alloc) cycle
            r = arrs(col)%rank
            if (arrs(col)%ext(r) < max(dst, src)) cycle
            per = 1
            do dm = 1, r - 1
                per = per*arrs(col)%ext(dm)
            end do
            d0 = (dst - 1)*per
            s0 = (src - 1)*per
            if (prog%arrays(col)%boxes) then
                ! An ALLOCATABLE component: a copy of the source's box.
                if (arrs(col)%iv(d0 + 1) /= 0) call box_release(int(arrs(col)%iv(d0 + 1)))
                arrs(col)%iv(d0 + 1) = 0
                if (arrs(col)%iv(s0 + 1) /= 0) arrs(col)%iv(d0 + 1) = box_clone(int(arrs(col)%iv(s0 + 1)))
                if (prog%arrays(col)%own_root > 0 .and. arrs(col)%iv(d0 + 1) /= 0) then
                    ! (Handles of objects this one owns: copied after the row.)
                    if (.not. allocated(owns)) allocate (owns(2, size(prog%hier(a)%v)))
                    nown = nown + 1
                    owns(1, nown) = int(arrs(col)%iv(d0 + 1))
                    owns(2, nown) = prog%arrays(col)%own_root
                end if
                cycle
            end if
            select case (arrs(col)%bank)
            case (BANK_INT); arrs(col)%iv(d0 + 1:d0 + per) = arrs(col)%iv(s0 + 1:s0 + per)
            case (BANK_REAL); arrs(col)%rv(d0 + 1:d0 + per) = arrs(col)%rv(s0 + 1:s0 + per)
            case (BANK_COMPLEX); arrs(col)%zv(d0 + 1:d0 + per) = arrs(col)%zv(s0 + 1:s0 + per)
            case (BANK_CHAR); arrs(col)%sv(d0 + 1:d0 + per) = arrs(col)%sv(s0 + 1:s0 + per)
            case default; arrs(col)%lv(d0 + 1:d0 + per) = arrs(col)%lv(s0 + 1:s0 + per)
            end select
            ! (A deferred-length CHARACTER leaf: whether each is allocated.)
            if (arrs(col)%heap_def) then
                do e = 1, per
                    if (element_defined(col, s0 + e)) then
                        call mark_defined(col, d0 + e)
                    else
                        call mark_undefined(col, d0 + e)
                    end if
                end do
            end if
        end do
        ! Each object owned through an ALLOCATABLE array component of the
        ! type's own type is copied in turn (a tree, to any depth).
        do c = 1, nown
            nb = owns(1, c)
            if (.not. associated(boxes(nb)%iv)) cycle
            do e = 1, size(boxes(nb)%iv, kind=i8)
                if (boxes(nb)%iv(e) <= 0) cycle
                ! (In two steps: the copy may reallocate boxes.)
                h = object_clone(owns(2, c), boxes(nb)%iv(e))
                boxes(nb)%iv(e) = h
            end do
        end do
    end subroutine row_copy

    !> A copy of object h of the hierarchy of root type root: its handle.
    recursive integer(i8) function object_clone(root, h) result(nh)
        integer, intent(in) :: root
        integer(i8), intent(in) :: h
        integer :: c, cnt
        cnt = prog%root_count(root)
        call take_object(root, cnt, nh)
        do c = 1, size(prog%hier(root)%v)
            call heap_grow(prog%hier(root)%v(c), ib(cnt))
        end do
        call row_copy(root, nh, h)
    end function object_clone

    !> Leaf array a of a heap of objects grows to hold count objects (its last
    !> dimension), keeping their values and defined flags; storage grows by
    !> doubling.
    subroutine heap_grow(a, count)
        !GCC$ ATTRIBUTES NOINLINE :: heap_grow
        integer, intent(in) :: a
        integer(i8), intent(in) :: count
        integer(i8) :: per, n, cap, old
        integer :: r, dm
        integer(i8), pointer, contiguous :: itmp(:)
        real(dp), pointer, contiguous :: rtmp(:)
        complex(dp), pointer, contiguous :: ztmp(:)
        logical, pointer, contiguous :: ltmp(:)
        type(string_t), pointer, contiguous :: stmp(:)
        logical, pointer, contiguous :: dtmp(:)
        r = arrs(a)%rank
        if (arrs(a)%alloc) then
            if (arrs(a)%ext(r) >= count) return
        end if
        per = 1
        do dm = 1, r - 1
            per = per*prog%arrays(a)%ext(dm)
        end do
        n = per*count
        if (.not. arrs(a)%alloc) then
            arrs(a)%lo(1:r) = 1
            arrs(a)%lo(1:r - 1) = prog%arrays(a)%lo(1:r - 1)
            arrs(a)%ext(1:r - 1) = prog%arrays(a)%ext(1:r - 1)
            arrs(a)%ext(r) = 0
            arrs(a)%n = 0
            arrs(a)%ndef = 0
            arrs(a)%owner = .true.
            arrs(a)%tracked = .false.
            arrs(a)%alloc = .true.
        end if
        old = arrs(a)%n
        cap = 0
        select case (arrs(a)%bank)
        case (BANK_INT); if (associated(arrs(a)%iv)) cap = size(arrs(a)%iv, kind=i8)
        case (BANK_REAL); if (associated(arrs(a)%rv)) cap = size(arrs(a)%rv, kind=i8)
        case (BANK_COMPLEX); if (associated(arrs(a)%zv)) cap = size(arrs(a)%zv, kind=i8)
        case (BANK_CHAR); if (associated(arrs(a)%sv)) cap = size(arrs(a)%sv, kind=i8)
        case default; if (associated(arrs(a)%lv)) cap = size(arrs(a)%lv, kind=i8)
        end select
        if (n > cap) then
            cap = max(n, 2*cap, 16_i8)
            select case (arrs(a)%bank)
            case (BANK_INT)
                allocate (itmp(cap))
                if (old > 0) itmp(1:old) = arrs(a)%iv(1:old)
                if (old > 0) call move_aliases()
                if (associated(arrs(a)%iv)) deallocate (arrs(a)%iv)
                arrs(a)%iv => itmp
            case (BANK_REAL)
                allocate (rtmp(cap))
                if (old > 0) rtmp(1:old) = arrs(a)%rv(1:old)
                if (old > 0) call move_aliases()
                if (associated(arrs(a)%rv)) deallocate (arrs(a)%rv)
                arrs(a)%rv => rtmp
            case (BANK_COMPLEX)
                allocate (ztmp(cap))
                if (old > 0) ztmp(1:old) = arrs(a)%zv(1:old)
                if (old > 0) call move_aliases()
                if (associated(arrs(a)%zv)) deallocate (arrs(a)%zv)
                arrs(a)%zv => ztmp
            case (BANK_CHAR)
                allocate (stmp(cap))
                if (old > 0) stmp(1:old) = arrs(a)%sv(1:old)
                if (old > 0) call move_aliases()
                if (associated(arrs(a)%sv)) deallocate (arrs(a)%sv)
                arrs(a)%sv => stmp
            case default
                allocate (ltmp(cap))
                if (old > 0) ltmp(1:old) = arrs(a)%lv(1:old)
                if (old > 0) call move_aliases()
                if (associated(arrs(a)%lv)) deallocate (arrs(a)%lv)
                arrs(a)%lv => ltmp
            end select
        end if
        ! New objects start as zeros (blanks, .false.); heap leaves do not
        ! track undefined elements, which would make every allocation O(n).
        if (n > old) then
            select case (arrs(a)%bank)
            case (BANK_INT); arrs(a)%iv(old + 1:n) = 0
            case (BANK_REAL); arrs(a)%rv(old + 1:n) = 0
            case (BANK_COMPLEX); arrs(a)%zv(old + 1:n) = 0
            case (BANK_CHAR)
                do cap = old + 1, n
                    arrs(a)%sv(cap)%s = repeat(' ', max(arrs(a)%clen, 0))
                end do
            case default; arrs(a)%lv(old + 1:n) = .false.
            end select
        end if
        if (arrs(a)%bank == BANK_CHAR .and. prog%arrays(a)%clen < 0) then
            ! Deferred-length CHARACTER: new objects' elements are undefined
            ! (unallocated); old flags are kept.
            if (.not. arrs(a)%heap_def) then
                if (associated(arrs(a)%def)) deallocate (arrs(a)%def)
                allocate (arrs(a)%def(size(arrs(a)%sv, kind=i8)))
                arrs(a)%def = .true.
                arrs(a)%ndef = old
                arrs(a)%heap_def = .true.
            else if (size(arrs(a)%def, kind=i8) < n) then
                allocate (dtmp(size(arrs(a)%sv, kind=i8)))
                dtmp(1:old) = arrs(a)%def(1:old)
                call move_def_aliases()
                deallocate (arrs(a)%def)
                arrs(a)%def => dtmp
            end if
            if (n > old) arrs(a)%def(old + 1:n) = .false.
            arrs(a)%tracked = .true.
            arrs(a)%n = n
        else
            arrs(a)%tracked = .false.
            if (associated(arrs(a)%def)) deallocate (arrs(a)%def)
            arrs(a)%n = n
            arrs(a)%ndef = n
        end if
        arrs(a)%ext(r) = count
        n = 1
        do dm = 1, r
            arrs(a)%mult(dm) = n
            n = n*arrs(a)%ext(dm)
        end do
    contains
        !> The storage of a moves to the new block (itmp, ...): every other
        !> descriptor whose elements are in the old one (a pointer to an
        !> object's component, a TYPE IS associate name, a bound dummy, a
        !> window), also those saved for recursive calls, moves with it to the
        !> same elements of the new block. (A heap's growth is invisible to
        !> the program, so its pointers must not dangle.)
        subroutine move_aliases()
            integer(c_intptr_t) :: base, esz
            integer :: k, j
            select case (arrs(a)%bank)
            case (BANK_INT)
                base = transfer(c_loc(arrs(a)%iv(1)), base)
                esz = storage_size(itmp(1))/8
            case (BANK_REAL)
                base = transfer(c_loc(arrs(a)%rv(1)), base)
                esz = storage_size(rtmp(1))/8
            case (BANK_COMPLEX)
                base = transfer(c_loc(arrs(a)%zv(1)), base)
                esz = storage_size(ztmp(1))/8
            case (BANK_CHAR)
                base = transfer(c_loc(arrs(a)%sv(1)), base)
                esz = storage_size(stmp(1))/8
            case default
                base = transfer(c_loc(arrs(a)%lv(1)), base)
                esz = storage_size(ltmp(1))/8
            end select
            do k = 1, size(arrs)
                if (k /= a) call move_alias(arrs(k), base, esz)
            end do
            if (allocated(boxes)) then
                do k = 1, size(boxes)
                    call move_alias(boxes(k), base, esz)
                end do
            end if
            do k = 1, nfs
                if (.not. allocated(fstack(k)%av)) cycle
                do j = 1, size(fstack(k)%av)
                    call move_alias(fstack(k)%av(j), base, esz)
                end do
            end do
            do k = 1, nviews
                do j = 1, size(views(k)%d)
                    call move_alias(views(k)%d(j), base, esz)
                end do
            end do
        end subroutine move_aliases

        !> Descriptor x moved to the new block if its elements are in the old
        !> one, which starts at address base, with elements of esz bytes.
        subroutine move_alias(x, base, esz)
            type(arr_t), intent(inout) :: x
            integer(c_intptr_t), intent(in) :: base, esz
            integer(c_intptr_t) :: at
            integer(i8) :: off, m
            if (x%owner .or. x%bank /= arrs(a)%bank) return
            select case (x%bank)
            case (BANK_INT)
                if (.not. associated(x%iv)) return
                m = size(x%iv, kind=i8)
                if (m == 0) return
                at = transfer(c_loc(x%iv(1)), at)
            case (BANK_REAL)
                if (.not. associated(x%rv)) return
                m = size(x%rv, kind=i8)
                if (m == 0) return
                at = transfer(c_loc(x%rv(1)), at)
            case (BANK_COMPLEX)
                if (.not. associated(x%zv)) return
                m = size(x%zv, kind=i8)
                if (m == 0) return
                at = transfer(c_loc(x%zv(1)), at)
            case (BANK_CHAR)
                if (.not. associated(x%sv)) return
                m = size(x%sv, kind=i8)
                if (m == 0) return
                at = transfer(c_loc(x%sv(1)), at)
            case default
                if (.not. associated(x%lv)) return
                m = size(x%lv, kind=i8)
                if (m == 0) return
                at = transfer(c_loc(x%lv(1)), at)
            end select
            if (at < base .or. at >= base + old*esz) return
            off = (at - base)/esz + 1
            select case (x%bank)
            case (BANK_INT); x%iv => itmp(off:off + m - 1)
            case (BANK_REAL); x%rv => rtmp(off:off + m - 1)
            case (BANK_COMPLEX); x%zv => ztmp(off:off + m - 1)
            case (BANK_CHAR); x%sv => stmp(off:off + m - 1)
            case default; x%lv => ltmp(off:off + m - 1)
            end select
        end subroutine move_alias

        !> The defined flags of a move to dtmp: descriptors that share them
        !> (a dummy bound to the leaf) move with them.
        subroutine move_def_aliases()
            integer :: k
            do k = 1, size(arrs)
                if (k == a) cycle
                if (.not. associated(arrs(k)%def)) cycle
                if (associated(arrs(k)%def, arrs(a)%def)) arrs(k)%def => dtmp(1:size(arrs(a)%def))
            end do
        end subroutine move_def_aliases
    end subroutine heap_grow

    !> A pointer target stops tracking undefined elements, so that its shared
    !> storage has no flags to keep consistent.
    subroutine untrack(a)
        integer, intent(in) :: a
        if (.not. arrs(a)%tracked) return
        call mark_all_defined(a)
        arrs(a)%tracked = .false.
    end subroutine untrack

    !> Dummy d shares the storage of array a from element ib(s) + 1 (0-based
    !> index ib(s)) on: an array element passed to an explicit-shape or
    !> assumed-size dummy array. It is rank 1 until OP_REBOUND.
    subroutine bind_at(d, a, s)
        !GCC$ ATTRIBUTES NOINLINE :: bind_at
        integer, intent(in) :: d, a, s
        integer(i8) :: off, n
        if (.not. arrs(a)%alloc) call not_allocated(a)
        if (arrs(d)%alloc) call arr_free(d)
        off = geti(s) + 1
        n = arrs(a)%n - off + 1
        select case (arrs(a)%bank)
        case (BANK_INT); arrs(d)%iv => arrs(a)%iv(off:arrs(a)%n)
        case (BANK_REAL); arrs(d)%rv => arrs(a)%rv(off:arrs(a)%n)
        case (BANK_COMPLEX); arrs(d)%zv => arrs(a)%zv(off:arrs(a)%n)
        case (BANK_CHAR); arrs(d)%sv => arrs(a)%sv(off:arrs(a)%n)
        case default; arrs(d)%lv => arrs(a)%lv(off:arrs(a)%n)
        end select
        nullify (arrs(d)%def)
        arrs(d)%ndef = n
        if (associated(arrs(a)%def)) then
            arrs(d)%def => arrs(a)%def(off:arrs(a)%n)
            arrs(d)%ndef = count(arrs(d)%def)
        end if
        arrs(d)%clen = arrs(a)%clen
        arrs(d)%owner = .false.
        arrs(d)%tracked = arrs(a)%tracked
        arrs(d)%n = n
        arrs(d)%lo = 1
        arrs(d)%ext = 0
        arrs(d)%ext(1) = n
        arrs(d)%mult = 0
        arrs(d)%mult(1) = 1
        arrs(d)%alloc = .true.
    end subroutine bind_at

    !> Undo bind_at after the call: dummy d no longer shares array a's
    !> storage, and a's count of defined elements is brought up to date.
    subroutine unbind_at(d, a)
        integer, intent(in) :: d, a
        if (associated(arrs(a)%def)) arrs(a)%ndef = count(arrs(a)%def(1:arrs(a)%n))
        nullify (arrs(d)%iv, arrs(d)%rv, arrs(d)%lv, arrs(d)%sv, arrs(d)%zv, arrs(d)%def)
        arrs(d)%owner = .true.
        arrs(d)%alloc = .false.
        arrs(d)%n = 0
        arrs(d)%ndef = 0
    end subroutine unbind_at

    !> An explicit-shape or assumed-size dummy d, bound to its actual argument,
    !> takes the bounds given by OP_ADIM (the last extent being the rest of
    !> the actual's elements when k = 1), which may not need more elements
    !> than the actual has.
    subroutine rebound(d, k)
        !GCC$ ATTRIBUTES NOINLINE :: rebound
        integer, intent(in) :: d, k
        integer(i8) :: avail, n, ext(MAX_RANK)
        integer :: r, dm
        if (.not. arrs(d)%alloc) return
        r = arrs(d)%rank
        avail = arrs(d)%n
        ext = 0
        do dm = 1, r
            ext(dm) = max(pend_hi(dm) - pend_lo(dm) + 1, 0_i8)
        end do
        if (k == 1) then
            ! (A partial last column: the elements of an assumed-size array
            ! are those of the actual from the one passed on (F2018
            ! 15.5.2.11), not whole columns.)
            n = product(ext(1:r - 1))
            ext(r) = 0
            if (n > 0) ext(r) = (avail + n - 1)/n
        end if
        if (k == 2 .and. arrs(d)%strided) then
            ! (A pointer, with its bounds: over its target's elements, which
            ! must be contiguous.)
            call fail('the target of pointer "'//aname(d)//'" with bounds must be contiguous')
        end if
        n = 1
        do dm = 1, r
            arrs(d)%mult(dm) = n
            n = n*ext(dm)
        end do
        if (n > avail .and. k == 2) call fail('the bounds of pointer "'//aname(d)//'" give '//int_str(n)// &
                                              ' elements, more than the '//int_str(avail)//' of its target')
        if (k == 1) n = min(n, avail)
        if (n > avail) call fail('dummy array "'//aname(d)//'" has '//int_str(n)//' elements, more than the '// &
                                 int_str(avail)//' of its actual argument')
        arrs(d)%lo(1:r) = pend_lo(1:r)
        arrs(d)%ext(1:r) = ext(1:r)
        arrs(d)%n = n
        if (associated(arrs(d)%def)) then
            arrs(d)%ndef = count(arrs(d)%def(1:n))
        else
            arrs(d)%ndef = n
        end if
    end subroutine rebound

    !> After a call: actual a takes back the defined flags of dummy d, which
    !> shared its storage and may have defined or undefined elements.
    subroutine unbind(d, a)
        integer, intent(in) :: d, a
        arrs(a)%def => arrs(d)%def
        arrs(a)%ndef = arrs(d)%ndef
        if (associated(arrs(a)%def) .and. arrs(d)%n /= arrs(a)%n) arrs(a)%ndef = count(arrs(a)%def(1:arrs(a)%n))
        ! (No flags: every element is defined, also those of an actual with
        ! more elements than the dummy.)
        if (.not. associated(arrs(a)%def)) arrs(a)%ndef = arrs(a)%n
        nullify (arrs(d)%iv, arrs(d)%rv, arrs(d)%lv, arrs(d)%sv, arrs(d)%zv, arrs(d)%def)
        arrs(d)%owner = .true.
        arrs(d)%alloc = .false.
        arrs(d)%n = 0
        arrs(d)%ndef = 0
    end subroutine unbind

    !> Slot a of bank given its -finit-... value (see sf_bytecode).
    subroutine finit_scalar(a, bank)
        integer, intent(in) :: a, bank
        select case (bank)
        case (BANK_INT); ib(a) = finit_ival; idf(a) = .true.
        case (BANK_REAL); rb(a) = finit_rval; rdf(a) = .true.
        case (BANK_COMPLEX); zb(a) = cmplx(finit_rval, finit_rval, kind=dp); zdf(a) = .true.
        case (BANK_CHAR)
            if (.not. allocated(cb(a)%s)) cb(a)%s = ''
            cb(a)%s = repeat(achar(finit_cval), len(cb(a)%s))
            cdf(a) = .true.
        case default; lb(a) = finit_lval; ldf(a) = .true.
        end select
    end subroutine finit_scalar

    !> Every element of array a given its bank's -finit-... value.
    subroutine finit_fill(a)
        integer, intent(in) :: a
        integer(i8) :: i
        if (arrs(a)%n == 0) return
        select case (arrs(a)%bank)
        case (BANK_INT); arrs(a)%iv(1:arrs(a)%n) = finit_ival
        case (BANK_REAL); arrs(a)%rv(1:arrs(a)%n) = finit_rval
        case (BANK_COMPLEX); arrs(a)%zv(1:arrs(a)%n) = cmplx(finit_rval, finit_rval, kind=dp)
        case (BANK_CHAR)
            do i = 1, arrs(a)%n
                if (.not. allocated(arrs(a)%sv(i)%s)) arrs(a)%sv(i)%s = repeat(' ', max(arrs(a)%clen, 0))
                arrs(a)%sv(i)%s = repeat(achar(finit_cval), len(arrs(a)%sv(i)%s))
            end do
        case default; arrs(a)%lv(1:arrs(a)%n) = finit_lval
        end select
        call mark_all_defined(a)
    end subroutine finit_fill

    subroutine all_undefined(a)
        integer, intent(in) :: a
        if (arrs(a)%n == 0) return
        if (.not. associated(arrs(a)%def)) allocate (arrs(a)%def(arrs(a)%n))
        arrs(a)%def = .false.
        arrs(a)%ndef = 0
    end subroutine all_undefined

    subroutine mark_undefined(id, i)
        integer, intent(in) :: id
        integer(i8), intent(in) :: i
        if (.not. arrs(id)%tracked) return
        if (.not. associated(arrs(id)%def)) then
            allocate (arrs(id)%def(arrs(id)%n))
            arrs(id)%def = .true.
            arrs(id)%ndef = arrs(id)%n
        end if
        if (arrs(id)%def(i)) then
            arrs(id)%def(i) = .false.
            arrs(id)%ndef = arrs(id)%ndef - 1
        end if
    end subroutine mark_undefined

    logical function element_defined(id, i) result(ok)
        integer, intent(in) :: id
        integer(i8), intent(in) :: i
        ok = .true.
        if (.not. arrs(id)%tracked) return
        if (arrs(id)%ndef >= arrs(id)%n) return
        ok = arrs(id)%def(i)
    end function element_defined

    !> Slot d receives element i of array a, defined or not.
    subroutine load_with_def(d, a, i)
        integer, intent(in) :: d, a
        integer(i8), intent(in) :: i
        logical :: ok
        ok = element_defined(a, i)
        select case (arrs(a)%bank)
        case (BANK_INT); ib(d) = arrs(a)%iv(i); idf(d) = ok
        case (BANK_REAL); rb(d) = arrs(a)%rv(i); rdf(d) = ok
        case (BANK_COMPLEX); zb(d) = arrs(a)%zv(i); zdf(d) = ok
        case (BANK_CHAR); cb(d)%s = arrs(a)%sv(i)%s; cdf(d) = ok
        case default; lb(d) = arrs(a)%lv(i); ldf(d) = ok
        end select
    end subroutine load_with_def

    !> Element i of array a receives slot s, defined or not.
    subroutine store_with_def(a, i, s)
        integer, intent(in) :: a, s
        integer(i8), intent(in) :: i
        logical :: ok
        select case (arrs(a)%bank)
        case (BANK_INT); arrs(a)%iv(i) = ib(s); ok = idf(s)
        case (BANK_REAL); arrs(a)%rv(i) = rb(s); ok = rdf(s)
        case (BANK_COMPLEX); arrs(a)%zv(i) = zb(s); ok = zdf(s)
        case (BANK_CHAR); arrs(a)%sv(i)%s = fit(cb(s)%s, arrs(a)%clen); ok = cdf(s)
        case default; arrs(a)%lv(i) = lb(s); ok = ldf(s)
        end select
        if (ok) then
            if (arrs(a)%tracked) call mark_defined(a, i)
        else
            call mark_undefined(a, i)
        end if
    end subroutine store_with_def

    !> Copy the current section into tracked temporary d, with defined flags.
    subroutine sec_getx(d)
        integer, intent(in) :: d
        integer(i8) :: pos(MAX_RANK), t, n, off
        integer :: s
        s = sec_arr
        call arr_allocate(d, spread(1_i8, dim=1, ncopies=MAX_RANK), sec_shape(), .true.)
        call sec_strides(d)
        ! (A zero-size section of a CHARACTER array has its element length.)
        if (arrs(d)%bank == BANK_CHAR) arrs(d)%zlen = element_len(s)
        n = sec_size()
        pos = 0
        do t = 1, n
            off = sec_offset(pos) + 1
            select case (arrs(s)%bank)
            case (BANK_INT); arrs(d)%iv(t) = arrs(s)%iv(off)
            case (BANK_REAL); arrs(d)%rv(t) = arrs(s)%rv(off)
            case (BANK_COMPLEX); arrs(d)%zv(t) = arrs(s)%zv(off)
            case (BANK_CHAR); arrs(d)%sv(t)%s = arrs(s)%sv(off)%s
            case default; arrs(d)%lv(t) = arrs(s)%lv(off)
            end select
            if (element_defined(s, off)) call mark_defined(d, t)
            call sec_advance(pos)
        end do
    end subroutine sec_getx

    !> Whether the current section has elements, no vector subscript, and
    !> its first and last elements as far apart as its size says (so that a
    !> pointer can share its storage).
    logical function sec_contiguous() result(yes)
        integer(i8) :: pos(MAX_RANK), off, last, n
        integer :: dm
        yes = .false.
        if (.not. arrs(sec_arr)%alloc) return
        n = sec_size()
        if (n == 0) return
        do dm = 1, arrs(sec_arr)%rank
            if (sec_kind(dm) == 3) return
        end do
        pos = 0
        off = sec_offset(pos) + 1
        do dm = 1, arrs(sec_arr)%rank
            pos(dm) = sec_cnt(dm) - 1
        end do
        last = sec_offset(pos) + 1
        yes = last - off + 1 == n
    end function sec_contiguous

    !> Copy temporary src back into the current section, with defined flags.
    subroutine sec_setx(src)
        integer, intent(in) :: src
        integer(i8) :: pos(MAX_RANK), t, n, off
        integer :: dst
        dst = sec_arr
        n = sec_size()
        pos = 0
        do t = 1, n
            off = sec_offset(pos) + 1
            select case (arrs(dst)%bank)
            case (BANK_INT); arrs(dst)%iv(off) = arrs(src)%iv(t)
            case (BANK_REAL); arrs(dst)%rv(off) = arrs(src)%rv(t)
            case (BANK_COMPLEX); arrs(dst)%zv(off) = arrs(src)%zv(t)
            case (BANK_CHAR); arrs(dst)%sv(off)%s = fit(arrs(src)%sv(t)%s, arrs(dst)%clen)
            case default; arrs(dst)%lv(off) = arrs(src)%lv(t)
            end select
            if (element_defined(src, t)) then
                if (arrs(dst)%tracked) call mark_defined(dst, off)
            else
                call mark_undefined(dst, off)
            end if
            call sec_advance(pos)
        end do
    end subroutine sec_setx

    subroutine check_result(a, bank, msg)
        integer, intent(in) :: a, bank, msg
        logical :: ok
        select case (bank)
        case (BANK_INT); ok = idf(a)
        case (BANK_REAL); ok = rdf(a)
        case (BANK_COMPLEX); ok = zdf(a)
        case (BANK_LOGICAL); ok = ldf(a)
        case (BANK_CHAR); ok = cdf(a)
        case default; ok = arrs(a)%alloc
        end select
        if (.not. ok) call fail(prog%strings(msg)%s)
    end subroutine check_result

    !> Elements of a CHARACTER array of fixed length start as blanks.
    subroutine blank_elements(id, n)
        integer, intent(in) :: id
        integer(i8), intent(in) :: n
        integer(i8) :: i
        do i = 1, n
            arrs(id)%sv(i)%s = repeat(' ', max(arrs(id)%clen, 0))
        end do
    end subroutine blank_elements

    subroutine arr_free(id)
        integer, intent(in) :: id
        if (arrs(id)%owner) then
            if (associated(arrs(id)%sv)) deallocate (arrs(id)%sv)
            if (associated(arrs(id)%iv)) deallocate (arrs(id)%iv)
            if (associated(arrs(id)%rv)) deallocate (arrs(id)%rv)
            if (associated(arrs(id)%lv)) deallocate (arrs(id)%lv)
            if (associated(arrs(id)%zv)) deallocate (arrs(id)%zv)
            if (associated(arrs(id)%def)) deallocate (arrs(id)%def)
        else
            nullify (arrs(id)%iv, arrs(id)%rv, arrs(id)%lv, arrs(id)%sv, arrs(id)%zv, arrs(id)%def)
            arrs(id)%owner = .true.
        end if
        arrs(id)%alloc = .false.
        arrs(id)%n = 0
        arrs(id)%ndef = 0
    end subroutine arr_free

    !> The element length of CHARACTER array a: its clen, or with deferred
    !> length that of its first element, or zlen when it has none.
    integer function element_len(a) result(l)
        integer, intent(in) :: a
        if (arrs(a)%clen >= 0) then
            l = arrs(a)%clen
        else if (arrs(a)%n > 0) then
            l = len(arrs(a)%sv(1)%s)
        else
            l = arrs(a)%zlen
        end if
    end function element_len

    subroutine realloc_like(d, a, keep_bounds)
        integer, intent(in) :: d, a
        logical, intent(in) :: keep_bounds
        if (keep_bounds) then
            call arr_allocate(d, arrs(a)%lo, arrs(a)%ext, .true.)
        else
            call arr_allocate(d, spread(1_i8, dim=1, ncopies=MAX_RANK), arrs(a)%ext, .true.)
        end if
    end subroutine realloc_like

    subroutine mark_defined(id, i)
        integer, intent(in) :: id
        integer(i8), intent(in) :: i
        if (arrs(id)%ndef >= arrs(id)%n) return
        if (arrs(id)%def(i)) return
        arrs(id)%def(i) = .true.
        arrs(id)%ndef = arrs(id)%ndef + 1
        ! A dummy sharing its actual's storage keeps the shared flags.
        if (arrs(id)%ndef == arrs(id)%n .and. arrs(id)%owner .and. .not. arrs(id)%heap_def) &
            deallocate (arrs(id)%def)
    end subroutine mark_defined

    subroutine mark_all_defined(id)
        integer, intent(in) :: id
        arrs(id)%ndef = arrs(id)%n
        if (associated(arrs(id)%def)) then
            if (arrs(id)%owner .and. .not. arrs(id)%heap_def) then
                deallocate (arrs(id)%def)
            else
                arrs(id)%def(1:arrs(id)%n) = .true.
            end if
        end if
    end subroutine mark_all_defined

    !> Stop if any element of array id is undefined.
    subroutine require_defined(id)
        integer, intent(in) :: id
        integer(i8) :: i
        if (.not. arrs(id)%tracked) return
        if (arrs(id)%ndef >= arrs(id)%n) return
        do i = 1, arrs(id)%n
            if (.not. arrs(id)%def(i)) call undefined_element(id, i - 1)
        end do
    end subroutine require_defined

    !> The elements of CHARACTER array a one after another, each of the
    !> element length: the records of an internal READ from a.
    function array_records(a) result(text)
        integer, intent(in) :: a
        character(:), allocatable :: text
        integer :: l
        integer(i8) :: i
        if (.not. arrs(a)%alloc) call not_allocated(a)
        l = element_len(a)
        allocate (character(l*arrs(a)%n) :: text)
        do i = 1, arrs(a)%n
            text((i - 1)*l + 1:i*l) = fit(arrs(a)%sv(i)%s, l)
        end do
    end function array_records

    !> Fail unless arrays a and b (both allocated) have the same shape, as
    !> an elemental operation or assignment of one to the other needs.
    subroutine conform(a, b)
        integer, intent(in) :: a, b
        if (.not. arrs(a)%alloc) call not_allocated(a)
        if (.not. arrs(b)%alloc) call not_allocated(b)
        if (arrs(a)%rank /= arrs(b)%rank) then
            call fail('array shapes do not conform: '//shape_str(a)//' and '//shape_str(b))
        else if (any(arrs(a)%ext(1:arrs(a)%rank) /= arrs(b)%ext(1:arrs(b)%rank))) then
            call fail('array shapes do not conform: '//shape_str(a)//' and '//shape_str(b))
        end if
    end subroutine conform

    !> Set every element of array a to the scalar in slot s.
    subroutine fill(a, s)
        integer, intent(in) :: a, s
        integer(i8) :: n
        type(string_t) :: v
        if (.not. arrs(a)%alloc) call not_allocated(a)
        n = arrs(a)%n
        select case (arrs(a)%bank)
        case (BANK_INT); if (n > 0) arrs(a)%iv(1:n) = geti(s)
        case (BANK_REAL); if (n > 0) arrs(a)%rv(1:n) = getr(s)
        case (BANK_COMPLEX); if (n > 0) arrs(a)%zv(1:n) = getz(s)
        case (BANK_CHAR)
            ! Built in a variable first: gfortran 14 has an internal compiler
            ! error on the constructor assigned straight to the section.
            if (n > 0) then
                v%s = fit(getc(s), arrs(a)%clen)
                arrs(a)%sv(1:n) = v
            end if
        case default; if (n > 0) arrs(a)%lv(1:n) = getl(s)
        end select
        call mark_all_defined(a)
    end subroutine fill

    subroutine copy_elements(a, d)
        integer, intent(in) :: a, d
        integer(i8) :: n
        n = arrs(a)%n
        if (n == 0) return
        select case (arrs(a)%bank)
        case (BANK_INT); arrs(d)%iv(1:n) = arrs(a)%iv(1:n)
        case (BANK_REAL); arrs(d)%rv(1:n) = arrs(a)%rv(1:n)
        case (BANK_COMPLEX); arrs(d)%zv(1:n) = arrs(a)%zv(1:n)
        case (BANK_CHAR); arrs(d)%sv(1:n) = arrs(a)%sv(1:n)
        case default; arrs(d)%lv(1:n) = arrs(a)%lv(1:n)
        end select
    end subroutine copy_elements

    ! ------------------------------------------------------------ array diagnostics
    function aname(id) result(s)
        integer, intent(in) :: id
        character(:), allocatable :: s
        integer :: k, dt, ios
        s = prog%arrays(id)%name
        if (len(s) == 0) s = '(temporary)'
        ! (A column of the heap of type dt, $heap#dt%c: the component c of an
        ! object of that type, which no variable names.)
        if (len(s) > 6 .and. allocated(prog%type_names)) then
            if (s(1:6) == '$heap#') then
                k = index(s, '%')
                if (k == 0) k = len(s) + 1
                read (s(7:k - 1), *, iostat=ios) dt
                if (ios /= 0) return
                if (dt < 1 .or. dt > size(prog%type_names)) return
                if (index(prog%type_names(dt)%s, '$') > 0) return
                s = '('//prog%type_names(dt)%s//' object)'//s(k:)
            end if
        end if
    end function aname

    function shape_str(id) result(s)
        integer, intent(in) :: id
        character(:), allocatable :: s
        integer :: dm
        s = '('
        do dm = 1, arrs(id)%rank
            if (dm > 1) s = s//','
            s = s//int_str(arrs(id)%ext(dm))
        end do
        s = s//')'
    end function shape_str

    subroutine not_allocated(id)
        integer, intent(in) :: id
        call check_absent(0, id)
        if (prog%arrays(id)%is_pointer) call fail('pointer "'//aname(id)//'" is not associated')
        if (index(prog%arrays(id)%name, '$heap#') == 1) call fail('a pointer to a derived type is null (not associated)')
        if (prog%arrays(id)%is_scalar) call fail('ALLOCATABLE variable "'//aname(id)//'" is not allocated')
        call fail('array "'//aname(id)//'" is not allocated')
    end subroutine not_allocated

    !> Element i (<= 0) of array a, for an access with the handle i = -v of
    !> view v: the view's pointer for heap column a, through the scratch
    !> array (a and i become it and 1); the type column gives the view's type.
    subroutine view_elem(a, i)
        !GCC$ ATTRIBUTES NOINLINE :: view_elem
        integer, intent(inout) :: a
        integer(i8), intent(inout) :: i
        integer :: v, k, t, s
        ! (A view's row in a CLASS(*) value, ANY_SHIFT + its handle.)
        if (i >= VIEW_ROW) i = i - ANY_SHIFT
        v = int(-i)
        if (.not. heap_col(a)) call fail('internal error: index '//int_str(i - 1)//' of array "'//aname(a)//'"')
        if (v < 1 .or. v > nviews) call fail('internal error: no view '//int_str(int(v, kind=i8)))
        t = views(v)%dt
        s = prog%view_scratch
        if (a == prog%hier(prog%type_root(t))%v(1)) then
            view_tid(1) = t
            call reset_entry(s)
            arrs(s)%bank = BANK_INT
            arrs(s)%iv => view_tid
            arrs(s)%n = 1
            arrs(s)%ndef = 1
            arrs(s)%lo(1) = 1
            arrs(s)%ext(1) = 1
            arrs(s)%mult(1) = 1
            arrs(s)%owner = .false.
            arrs(s)%alloc = .true.
        else
            do k = 1, size(prog%view_cols(t)%v)
                if (prog%view_cols(t)%v(k) == a) exit
            end do
            if (k > size(prog%view_cols(t)%v)) &
                call fail('a pointer to a '//prog%type_names(t)%s//' variable has no component "'//aname(a)//'"')
            arrs(s) = views(v)%d(k)
        end if
        a = s
        i = 1
    end subroutine view_elem

    !> Slot d = element i (<= 0, a view's) of heap column a, as OP_ALOADX.
    subroutine view_load(d, a, i)
        integer, intent(in) :: d, a
        integer(i8), intent(in) :: i
        integer :: ea
        integer(i8) :: ei
        ea = a
        ei = i
        call view_elem(ea, ei)
        call load_with_def(d, ea, ei)
    end subroutine view_load

    !> Element i (<= 0, a view's) of heap column a = slot c, as OP_ASTOREX.
    subroutine view_store(a, i, c)
        integer, intent(in) :: a, c
        integer(i8), intent(in) :: i
        integer :: ea
        integer(i8) :: ei
        ea = a
        ei = i
        call view_elem(ea, ei)
        call store_with_def(ea, ei, c)
    end subroutine view_store

    !> `OP_VIEW`: slot d = the handle of a view of type t whose pointers are
    !> arrays b to b + n - 1 (an existing view with the same pointers, or a
    !> new one).
    subroutine make_view(d, t, b, n)
        !GCC$ ATTRIBUTES NOINLINE :: make_view
        integer, intent(in) :: d, t, b, n
        integer :: k, v, sz, slot
        integer(c_intptr_t) :: key
        type(view_t), allocatable :: tmp(:)
        key = 0
        if (n > 0) key = elem_addr(arrs(b))
        if (.not. allocated(view_hash)) then
            allocate (view_hash(1024))
            view_hash = 0
        end if
        sz = size(view_hash)
        slot = int(modulo(ieor(key/8, int(t, kind=c_intptr_t)*40503_c_intptr_t), int(sz, kind=c_intptr_t))) + 1
        do
            v = view_hash(slot)
            if (v == 0) exit
            if (same_view(v)) then
                call seti(d, -int(v, kind=i8))
                return
            end if
            slot = modulo(slot, sz) + 1
        end do
        if (.not. allocated(views)) allocate (views(64))
        if (nviews == size(views)) then
            allocate (tmp(2*nviews))
            tmp(1:nviews) = views(1:nviews)
            call move_alloc(tmp, views)
        end if
        nviews = nviews + 1
        views(nviews)%dt = t
        allocate (views(nviews)%d(n))
        do k = 1, n
            views(nviews)%d(k) = arrs(b + k - 1)
            views(nviews)%d(k)%owner = .false.
        end do
        view_hash(slot) = nviews
        if (2*nviews > sz) call rehash()
        call seti(d, -int(nviews, kind=i8))
    contains
        logical function same_view(v) result(yes)
            integer, intent(in) :: v
            integer :: j
            yes = .false.
            if (views(v)%dt /= t .or. size(views(v)%d) /= n) return
            do j = 1, n
                if (views(v)%d(j)%bank /= arrs(b + j - 1)%bank) return
                if (elem_addr(views(v)%d(j)) /= elem_addr(arrs(b + j - 1))) return
            end do
            yes = .true.
        end function same_view

        subroutine rehash()
            integer :: j, s2, nsz
            integer(c_intptr_t) :: kk
            nsz = 2*size(view_hash)
            deallocate (view_hash)
            allocate (view_hash(nsz))
            view_hash = 0
            do j = 1, nviews
                kk = 0
                if (size(views(j)%d) > 0) kk = elem_addr(views(j)%d(1))
                s2 = int(modulo(ieor(kk/8, int(views(j)%dt, kind=c_intptr_t)*40503_c_intptr_t), int(nsz, kind=c_intptr_t))) + 1
                do while (view_hash(s2) /= 0)
                    s2 = modulo(s2, nsz) + 1
                end do
                view_hash(s2) = j
            end do
        end subroutine rehash
    end subroutine make_view

    !> The address of the first element of x's storage (0 if none).
    integer(c_intptr_t) function elem_addr(x) result(ad)
        type(arr_t), intent(in) :: x
        ad = 0
        select case (x%bank)
        case (BANK_INT); if (associated(x%iv)) ad = transfer(c_loc(x%iv(1)), ad)
        case (BANK_REAL); if (associated(x%rv)) ad = transfer(c_loc(x%rv(1)), ad)
        case (BANK_COMPLEX); if (associated(x%zv)) ad = transfer(c_loc(x%zv(1)), ad)
        case (BANK_CHAR); if (associated(x%sv)) ad = transfer(c_loc(x%sv(1)), ad)
        case default; if (associated(x%lv)) ad = transfer(c_loc(x%lv(1)), ad)
        end select
    end function elem_addr

    !> Object dst of the hierarchy of root type a takes the values of view v
    !> (a copy of the structure the view points to).
    subroutine row_from_view(a, dst, v)
        integer, intent(in) :: a
        integer(i8), intent(in) :: dst
        integer, intent(in) :: v
        integer :: c, col, k, t
        t = views(v)%dt
        do c = 1, size(prog%hier(a)%v)
            col = prog%hier(a)%v(c)
            if (.not. arrs(col)%alloc) cycle
            if (arrs(col)%ext(arrs(col)%rank) < dst) cycle
            if (c == 1) then
                arrs(col)%iv(dst) = t
                cycle
            end if
            do k = 1, size(prog%view_cols(t)%v)
                if (prog%view_cols(t)%v(k) == col) exit
            end do
            if (k > size(prog%view_cols(t)%v)) cycle
            associate (x => views(v)%d(k))
                select case (arrs(col)%bank)
                case (BANK_INT); arrs(col)%iv(dst) = x%iv(1)
                case (BANK_REAL); arrs(col)%rv(dst) = x%rv(1)
                case (BANK_COMPLEX); arrs(col)%zv(dst) = x%zv(1)
                case (BANK_CHAR); arrs(col)%sv(dst) = x%sv(1)
                case default; arrs(col)%lv(dst) = x%lv(1)
                end select
            end associate
        end do
    end subroutine row_from_view

    subroutine out_of_bounds(id, dm, x)
        integer, intent(in) :: id, dm
        integer(i8), intent(in) :: x
        character(:), allocatable :: where
        if (dm == arrs(id)%rank .and. index(prog%arrays(id)%name, '$heap#') == 1) then
            ! The handle of a pointer to a derived type.
            if (x == 0) call fail('a pointer to a derived type is null (not associated)')
            call fail('a pointer to a derived type is not associated with an object')
        end if
        if (arrs(id)%rank == 1) then
            where = 'of array "'//aname(id)//'"'
        else
            where = 'of dimension '//int_str(int(dm, kind=i8))//' of array "'//aname(id)//'"'
        end if
        call fail('index '//int_str(x)//' is outside the bounds '//int_str(arrs(id)%lo(dm))//':'// &
                  int_str(arrs(id)%lo(dm) + arrs(id)%ext(dm) - 1)//' '//where)
    end subroutine out_of_bounds

    subroutine undefined_element(id, lin)
        integer, intent(in) :: id
        integer(i8), intent(in) :: lin
        character(:), allocatable :: s
        integer :: dm
        s = aname(id)//'('
        do dm = 1, arrs(id)%rank
            if (dm > 1) s = s//','
            s = s//int_str(arrs(id)%lo(dm) + mod(lin/arrs(id)%mult(dm), arrs(id)%ext(dm)))
        end do
        call fail('array element "'//s//')" is used before it is defined')
    end subroutine undefined_element

    !> Value of a DIM= argument in slot s, checked against the rank of array a.
    integer function dim_arg(a, s) result(dm)
        integer, intent(in) :: a, s
        integer(i8) :: x
        x = geti(s)
        if (x < 1 .or. x > arrs(a)%rank) &
            call fail('DIM='//int_str(x)//' is out of range for an array of rank '//int_str(int(arrs(a)%rank, kind=i8)))
        dm = int(x)
    end function dim_arg

    !> LBOUND or UBOUND of dimension dm; a zero-extent dimension has bounds 1:0.
    integer(i8) function bound(a, dm, upper) result(r)
        integer, intent(in) :: a, dm
        logical, intent(in) :: upper
        if (arrs(a)%ext(dm) == 0) then
            r = merge(0_i8, 1_i8, upper)
        else if (upper) then
            r = arrs(a)%lo(dm) + arrs(a)%ext(dm) - 1
        else
            r = arrs(a)%lo(dm)
        end if
        if (r > MAX4 .or. r < MIN4) call fail('the bound of the array does not fit in INTEGER(4)')
    end function bound

    ! ------------------------------------------------------------ sections
    subroutine sec_range(dm, slo, shi, sst)
        integer, intent(in) :: dm, slo, shi, sst
        integer(i8) :: lo, hi, st, cnt, last, alo, ahi
        alo = arrs(sec_arr)%lo(dm)
        ahi = alo + arrs(sec_arr)%ext(dm) - 1
        lo = alo
        hi = ahi
        st = 1
        if (slo /= 0) lo = geti(slo)
        if (shi /= 0) hi = geti(shi)
        if (sst /= 0) st = geti(sst)
        if (st == 0) call fail('the stride of an array section is zero')
        if ((st > 0 .and. hi < lo) .or. (st < 0 .and. hi > lo)) then
            cnt = 0
        else
            cnt = (hi - lo)/st + 1
            last = lo + (cnt - 1)*st
            if (lo < alo .or. lo > ahi) call out_of_bounds(sec_arr, dm, lo)
            if (last < alo .or. last > ahi) call out_of_bounds(sec_arr, dm, last)
        end if
        sec_kind(dm) = 2; sec_first(dm) = lo; sec_step(dm) = st; sec_cnt(dm) = cnt
        call sec_partial(dm)
    end subroutine sec_range

    subroutine sec_vector(dm, v)
        integer, intent(in) :: dm, v
        integer(i8) :: i, x
        if (.not. arrs(v)%alloc) call not_allocated(v)
        call require_defined(v)
        do i = 1, arrs(v)%n
            x = arrs(v)%iv(i)
            if (x < arrs(sec_arr)%lo(dm) .or. x >= arrs(sec_arr)%lo(dm) + arrs(sec_arr)%ext(dm)) &
                call out_of_bounds(sec_arr, dm, x)
        end do
        sec_kind(dm) = 3; sec_vec(dm) = v; sec_cnt(dm) = arrs(v)%n
        call sec_partial(dm)
    end subroutine sec_vector

    !> Once dimension dm, the last, of the current section is set: for an
    !> assumed-size dummy whose last column is partial (fewer elements than
    !> its extents give), whether the section's last element is one of them.
    subroutine sec_partial(dm)
        integer, intent(in) :: dm
        integer :: k
        integer(i8) :: off, x
        if (dm /= arrs(sec_arr)%rank) return
        if (arrs(sec_arr)%n >= arrs(sec_arr)%ext(dm)*arrs(sec_arr)%mult(dm)) return
        if (sec_size() == 0) return
        off = 0
        do k = 1, dm
            select case (sec_kind(k))
            case (1); x = sec_first(k)
            case (2); x = max(sec_first(k), sec_first(k) + (sec_cnt(k) - 1)*sec_step(k))
            case default; x = maxval(arrs(sec_vec(k))%iv(1:arrs(sec_vec(k))%n))
            end select
            off = off + (x - arrs(sec_arr)%lo(k))*arrs(sec_arr)%mult(k)
        end do
        if (off >= arrs(sec_arr)%n) call past_last(sec_arr, dm, &
                                                     arrs(sec_arr)%lo(dm) + arrs(sec_arr)%ext(dm) - 1)
    end subroutine sec_partial

    !> An element past the last of assumed-size dummy id, whose last column
    !> (index x of dimension dm) has fewer elements than its other extents
    !> give: the actual argument ends there.
    subroutine past_last(id, dm, x)
        integer, intent(in) :: id, dm
        integer(i8), intent(in) :: x
        call fail('an element of column '//int_str(x)//' of dimension '//int_str(int(dm, kind=i8))//' of array "'// &
                  aname(id)//'" is past the last of the '//int_str(arrs(id)%n)//' elements of its actual argument')
    end subroutine past_last

    !> Extents of the section's non-scalar dimensions.
    function sec_shape() result(ext)
        integer(i8) :: ext(MAX_RANK)
        integer :: dm, r
        ext = 0
        r = 0
        do dm = 1, arrs(sec_arr)%rank
            if (sec_kind(dm) /= 1) then
                r = r + 1
                ext(r) = sec_cnt(dm)
            end if
        end do
    end function sec_shape

    integer(i8) function sec_size() result(n)
        integer :: dm
        n = 1
        do dm = 1, arrs(sec_arr)%rank
            n = n*sec_cnt(dm)
        end do
    end function sec_size

    !> 0-based offset in the section's array of the element at position pos
    !> (0-based counters per dimension).
    integer(i8) function sec_offset(pos) result(off)
        integer(i8), intent(in) :: pos(:)
        integer :: dm
        integer(i8) :: x
        off = 0
        do dm = 1, arrs(sec_arr)%rank
            select case (sec_kind(dm))
            case (1); x = sec_first(dm)
            case (2); x = sec_first(dm) + pos(dm)*sec_step(dm)
            case default; x = arrs(sec_vec(dm))%iv(pos(dm) + 1)
            end select
            off = off + (x - arrs(sec_arr)%lo(dm))*arrs(sec_arr)%mult(dm)
        end do
    end function sec_offset

    !> `OP_SEC_OFFSETS`: each element of the current section, its storage
    !> offset onto constructor d and its value onto constructor a, from array
    !> b (of as many elements) or the scalar in slot c when b = 0.
    subroutine sec_offsets(d, a, b, c)
        integer, intent(in) :: d, a, b, c
        integer(i8) :: n, i, m, pos(MAX_RANK)
        n = sec_size()
        if (b /= 0) then
            if (.not. arrs(b)%alloc) call not_allocated(b)
            if (arrs(b)%n /= n) call fail('the value of a FORALL assignment has '//int_str(arrs(b)%n)// &
                                          ' elements, its target section '//int_str(n))
            call acon_append(a, b)
        else
            do i = 1, n
                call acon_push(a, c)
            end do
        end if
        m = arrs(d)%n
        call acon_reserve(d, m + n)
        pos = 0
        do i = 1, n
            arrs(d)%iv(m + i) = sec_offset(pos)
            call sec_advance(pos)
        end do
        arrs(d)%n = m + n
        arrs(d)%ndef = m + n
    end subroutine sec_offsets

    subroutine sec_advance(pos)
        integer(i8), intent(inout) :: pos(:)
        integer :: dm
        do dm = 1, arrs(sec_arr)%rank
            pos(dm) = pos(dm) + 1
            if (pos(dm) < sec_cnt(dm)) return
            pos(dm) = 0
        end do
    end subroutine sec_advance

    !> Copy d of the current section remembers the section's memory strides
    !> (none for a vector subscript, whose copy is like an expression's).
    subroutine sec_strides(d)
        integer, intent(in) :: d
        integer :: dm, r
        r = 0
        do dm = 1, arrs(sec_arr)%rank
            select case (sec_kind(dm))
            case (2)
                r = r + 1
                arrs(d)%mstride(r) = mem_stride(sec_arr, dm)*sec_step(dm)
            case (3)
                return
            end select
        end do
        arrs(d)%strided = .true.
    end subroutine sec_strides

    !> The memory stride of dimension dm of array a.
    integer(i8) function mem_stride(a, dm) result(st)
        integer, intent(in) :: a, dm
        if (arrs(a)%strided) then
            st = arrs(a)%mstride(dm)
        else
            st = arrs(a)%mult(dm)
        end if
    end function mem_stride

    !> IS_CONTIGUOUS as gfortran's run-time test: each dimension's memory
    !> stride is the product of the extents before it. For array a, or (a = 0)
    !> the current section.
    logical function contiguous_now(a) result(yes)
        integer, intent(in) :: a
        integer(i8) :: cum
        integer :: dm
        yes = .true.
        cum = 1
        if (a /= 0) then
            if (.not. arrs(a)%alloc) call not_allocated(a)
            do dm = 1, arrs(a)%rank
                if (mem_stride(a, dm) /= cum) yes = .false.
                cum = cum*arrs(a)%ext(dm)
            end do
            return
        end if
        do dm = 1, arrs(sec_arr)%rank
            select case (sec_kind(dm))
            case (2)
                if (mem_stride(sec_arr, dm)*sec_step(dm) /= cum) yes = .false.
                cum = cum*sec_cnt(dm)
            case (3)
                yes = .true.
                return
            end select
        end do
    end function contiguous_now

    !> Copy the current section (set up by OP_SEC_BEGIN and the subscript ops
    !> that follow it) into new array d, of the section's shape; an undefined
    !> element of a tracked array is an error.
    subroutine sec_get(d)
        integer, intent(in) :: d
        integer(i8) :: pos(MAX_RANK), t, n, off
        integer :: s
        s = sec_arr
        call arr_allocate(d, spread(1_i8, dim=1, ncopies=MAX_RANK), sec_shape(), .false.)
        call sec_strides(d)
        ! (A zero-size section of a CHARACTER array has its element length.)
        if (arrs(d)%bank == BANK_CHAR) arrs(d)%zlen = element_len(s)
        n = sec_size()
        pos = 0
        do t = 1, n
            off = sec_offset(pos) + 1
            if (arrs(s)%tracked) then
                if (arrs(s)%ndef < arrs(s)%n) then
                    if (.not. arrs(s)%def(off)) call undefined_element(s, off - 1)
                end if
            end if
            select case (arrs(s)%bank)
            case (BANK_INT); arrs(d)%iv(t) = arrs(s)%iv(off)
            case (BANK_REAL); arrs(d)%rv(t) = arrs(s)%rv(off)
            case (BANK_COMPLEX); arrs(d)%zv(t) = arrs(s)%zv(off)
            case (BANK_CHAR); arrs(d)%sv(t)%s = arrs(s)%sv(off)%s
            case default; arrs(d)%lv(t) = arrs(s)%lv(off)
            end select
            call sec_advance(pos)
        end do
    end subroutine sec_get

    !> Store array src (or, when src == 0, the scalar in slot s) into the section.
    !> With keep_def, an element of src that is undefined makes the element it
    !> replaces undefined, instead of being an error: an assignment that only
    !> copies a variable, of which the elements not set are never used.
    subroutine sec_set(src, s, fit_len, keep_def)
        integer, intent(in) :: src, s
        ! (Values fitted to the length of the elements they replace.)
        logical, intent(in) :: fit_len, keep_def
        integer(i8) :: pos(MAX_RANK), t, n, off, ext(MAX_RANK), iv
        real(dp) :: rv
        complex(dp) :: zv
        logical :: lv
        character(:), allocatable :: sv
        integer :: dst, r
        dst = sec_arr
        n = sec_size()
        if (src /= 0) then
            if (.not. arrs(src)%alloc) call not_allocated(src)
            ext = sec_shape()
            r = arrs(src)%rank
            if (any(ext(1:r) /= arrs(src)%ext(1:r))) &
                call fail('array shapes do not conform: '//section_shape_str(ext, r)//' and '//shape_str(src))
            if (.not. keep_def) call require_defined(src)
        else
            select case (arrs(dst)%bank)
            case (BANK_INT); iv = geti(s)
            case (BANK_REAL); rv = getr(s)
            case (BANK_COMPLEX); zv = getz(s)
            case (BANK_CHAR); sv = getc(s)
            case default; lv = getl(s)
            end select
        end if
        pos = 0
        do t = 1, n
            off = sec_offset(pos) + 1
            select case (arrs(dst)%bank)
            case (BANK_INT)
                if (src /= 0) iv = arrs(src)%iv(t)
                arrs(dst)%iv(off) = iv
            case (BANK_REAL)
                if (src /= 0) rv = arrs(src)%rv(t)
                arrs(dst)%rv(off) = rv
            case (BANK_COMPLEX)
                if (src /= 0) zv = arrs(src)%zv(t)
                arrs(dst)%zv(off) = zv
            case (BANK_CHAR)
                if (src /= 0) sv = arrs(src)%sv(t)%s
                if (fit_len) then
                    arrs(dst)%sv(off)%s = fit_element(sv, dst, off)
                else
                    arrs(dst)%sv(off)%s = fit(sv, arrs(dst)%clen)
                end if
            case default
                if (src /= 0) lv = arrs(src)%lv(t)
                arrs(dst)%lv(off) = lv
            end select
            if (keep_def) then
                if (.not. element_defined(src, t)) then
                    call mark_undefined(dst, off)
                else if (arrs(dst)%tracked) then
                    call mark_defined(dst, off)
                end if
            else if (arrs(dst)%tracked) then
                call mark_defined(dst, off)
            end if
            call sec_advance(pos)
        end do
    end subroutine sec_set

    function section_shape_str(ext, r) result(s)
        integer(i8), intent(in) :: ext(:)
        integer, intent(in) :: r
        character(:), allocatable :: s
        integer :: dm
        s = '('
        do dm = 1, r
            if (dm > 1) s = s//','
            s = s//int_str(ext(dm))
        end do
        s = s//')'
    end function section_shape_str

    ! ------------------------------------------------------------ array intrinsics
    !> LBOUND, UBOUND (which = B_LBOUND, B_UBOUND) or SHAPE (otherwise) of
    !> array a, without DIM: the rank-1 array d of one value per dimension.
    subroutine bounds_array(d, a, which)
        integer, intent(in) :: d, a, which
        integer :: dm
        integer(i8) :: one(MAX_RANK), ext(MAX_RANK)
        if (.not. arrs(a)%alloc) call not_allocated(a)
        one = 1
        ext = 0
        ext(1) = arrs(a)%rank
        call arr_allocate(d, one, ext, .false.)
        do dm = 1, arrs(a)%rank
            select case (which)
            case (B_LBOUND); arrs(d)%iv(dm) = bound(a, dm, .false.)
            case (B_UBOUND); arrs(d)%iv(dm) = bound(a, dm, .true.)
            case default
                if (arrs(a)%ext(dm) > MAX4) call fail('the extent of the array does not fit in INTEGER(4)')
                arrs(d)%iv(dm) = arrs(a)%ext(dm)
            end select
        end do
    end subroutine bounds_array

    !> Subscripts (counted from 1) of linear index in slot s of array a, or
    !> zeros when the index is negative (nothing was found).
    subroutine lin_to_sub(d, s, a)
        integer, intent(in) :: d, s, a
        integer :: dm
        integer(i8) :: one(MAX_RANK), ext(MAX_RANK), lin
        one = 1
        ext = 0
        ext(1) = arrs(a)%rank
        call arr_allocate(d, one, ext, .false.)
        lin = geti(s)
        do dm = 1, arrs(a)%rank
            if (lin < 0) then
                arrs(d)%iv(dm) = 0
            else
                arrs(d)%iv(dm) = mod(lin/arrs(a)%mult(dm), arrs(a)%ext(dm)) + 1
            end if
        end do
    end subroutine lin_to_sub

    !> Reduction of array a along the dimension in slot sdim.
    subroutine reduce_dim(d, a, sdim, which)
        integer, intent(in) :: d, a, sdim, which
        integer :: dm, j, r, k
        integer(i8) :: one(MAX_RANK), ext(MAX_RANK), lstride, e, nouter, il, ih, jj, src, dst
        integer(i8) :: iacc
        real(dp) :: racc, v
        complex(dp) :: zacc
        logical :: lacc
        if (.not. arrs(a)%alloc) call not_allocated(a)
        dm = dim_arg(a, sdim)
        call require_defined(a)
        r = arrs(a)%rank
        one = 1
        ext = 0
        j = 0
        do k = 1, r
            if (k /= dm) then
                j = j + 1
                ext(j) = arrs(a)%ext(k)
            end if
        end do
        call arr_allocate(d, one, ext, .false.)
        lstride = arrs(a)%mult(dm)
        e = arrs(a)%ext(dm)
        nouter = 1
        do k = dm + 1, r
            nouter = nouter*arrs(a)%ext(k)
        end do
        k = arrs(a)%kind
        do ih = 0, nouter - 1
            do il = 0, lstride - 1
                dst = il + lstride*ih + 1
                select case (arrs(a)%bank)
                case (BANK_INT)
                    select case (which)
                    case (R_SUM, R_IANY, R_IPARITY); iacc = 0
                    case (R_IALL); iacc = -1
                    case (R_PRODUCT); iacc = 1
                    case (R_MAXVAL); iacc = int_min(k)
                    case default; iacc = int_max(k)
                    end select
                    do jj = 0, e - 1
                        src = il + lstride*(jj + e*ih) + 1
                        select case (which)
                        case (R_SUM)
                            iacc = checked_add(iacc, arrs(a)%iv(src), k)
                        case (R_IANY); iacc = ior(iacc, arrs(a)%iv(src))
                        case (R_IALL); iacc = iand(iacc, arrs(a)%iv(src))
                        case (R_IPARITY); iacc = ieor(iacc, arrs(a)%iv(src))
                        case (R_PRODUCT); iacc = checked_mul(iacc, arrs(a)%iv(src), k)
                        case (R_MAXVAL); iacc = max(iacc, arrs(a)%iv(src))
                        case default; iacc = min(iacc, arrs(a)%iv(src))
                        end select
                    end do
                    arrs(d)%iv(dst) = iacc
                case (BANK_REAL)
                    if (which == R_NORM2) then
                        arrs(d)%rv(dst) = norm2_of(arrs(a)%rv, il + lstride*e*ih + 1, lstride, e, k, .false.)
                        cycle
                    end if
                    select case (which)
                    case (R_SUM); racc = 0
                    case (R_PRODUCT); racc = 1
                    case (R_MAXVAL); racc = -huge_real(k)
                    case default; racc = huge_real(k)
                    end select
                    do jj = 0, e - 1
                        v = arrs(a)%rv(il + lstride*(jj + e*ih) + 1)
                        select case (which)
                        case (R_SUM); racc = round_kind(racc + v, k)
                        case (R_PRODUCT); racc = round_kind(racc*v, k)
                        case (R_MAXVAL); if (v > racc) racc = v
                        case default; if (v < racc) racc = v
                        end select
                    end do
                    arrs(d)%rv(dst) = racc
                case (BANK_COMPLEX)
                    if (k == 16) then
                        arrs(d)%zv(dst) = transfer(quad_reduce(), (0.0_dp, 0.0_dp))
                        cycle
                    end if
                    zacc = merge((1.0_dp, 0.0_dp), (0.0_dp, 0.0_dp), which == R_PRODUCT)
                    do jj = 0, e - 1
                        if (which == R_PRODUCT) then
                            zacc = zround(zacc*arrs(a)%zv(il + lstride*(jj + e*ih) + 1), k)
                        else
                            zacc = zround(zacc + arrs(a)%zv(il + lstride*(jj + e*ih) + 1), k)
                        end if
                    end do
                    arrs(d)%zv(dst) = zacc
                case (BANK_CHAR)
                    ! COMPLEX(16) (SUM, PRODUCT): the elements' bytes.
                    block
                        complex(qp) :: qacc, x
                        qacc = merge((1.0_qp, 0.0_qp), (0.0_qp, 0.0_qp), which == R_PRODUCT)
                        do jj = 0, e - 1
                            x = transfer(arrs(a)%sv(il + lstride*(jj + e*ih) + 1)%s, x)
                            if (which == R_PRODUCT) then
                                qacc = qacc*x
                            else
                                qacc = qacc + x
                            end if
                        end do
                        arrs(d)%sv(dst)%s = cq_bytes(qacc)
                    end block
                case default
                    select case (which)
                    case (R_COUNT); iacc = 0
                    case (R_ANY, R_PARITY); lacc = .false.
                    case default; lacc = .true.
                    end select
                    do jj = 0, e - 1
                        src = il + lstride*(jj + e*ih) + 1
                        select case (which)
                        case (R_COUNT); if (arrs(a)%lv(src)) iacc = iacc + 1
                        case (R_ANY); lacc = lacc .or. arrs(a)%lv(src)
                        case (R_PARITY); lacc = lacc .neqv. arrs(a)%lv(src)
                        case default; lacc = lacc .and. arrs(a)%lv(src)
                        end select
                    end do
                    if (which == R_COUNT) then
                        if (iacc > MAX4) call overflow()
                        arrs(d)%iv(dst) = iacc
                    else
                        arrs(d)%lv(dst) = lacc
                    end if
                end select
            end do
        end do
    contains
        !> The reduction of the REAL(16) elements il + lstride*(jj + e*ih) + 1,
        !> jj = 0 .. e - 1, as gfortran's own intrinsics of real(16) give it.
        real(qp) function quad_reduce() result(r)
            real(qp), allocatable :: q(:)
            q = transfer(arrs(a)%zv(il + lstride*e*ih + 1:il + lstride*(e - 1 + e*ih) + 1:lstride), 0.0_qp, e)
            select case (which)
            case (R_SUM); r = sum(q)
            case (R_PRODUCT); r = product(q)
            case (R_MAXVAL); r = maxval(q)
            case (R_MINVAL); r = minval(q)
            case default; r = norm2(q)
            end select
        end function quad_reduce
    end subroutine reduce_dim

    real(dp) function huge_real(k)
        integer, intent(in) :: k
        if (k == 4) then
            huge_real = real(huge(1.0_sp), kind=dp)
        else
            huge_real = huge(1.0_dp)
        end if
    end function huge_real

    !> NORM2 of the n elements x(first), x(first + stride), ... of kind k, as
    !> gfortran computes it: a sum of squares scaled by the largest magnitude
    !> so far (starting from 1), each operation rounded to kind k. When the
    !> scale grows, the code gfortran generates inline for a whole array
    !> (whole) computes r*(v*v). The DIM= form (not whole) is libgfortran's
    !> own, called here: it computes (r*v)*v, and on ARM, where the library
    !> is compiled with fused multiply-adds, rounds differently again.
    real(dp) function norm2_of(x, first, stride, n, k, whole) result(r)
        real(dp), intent(in) :: x(:)
        integer(i8), intent(in) :: first, stride, n
        integer, intent(in) :: k
        logical, intent(in) :: whole
        real(dp) :: scale, absx, val
        real(sp), allocatable :: t4(:, :)
        real(dp), allocatable :: t8(:, :)
        integer(i8) :: i
        if (.not. whole .and. (k == 4 .or. k == 8)) then
            ! (In an ASSOCIATE, so that gfortran calls the library.)
            if (k == 4) then
                allocate (t4(n, 1))
                do i = 0, n - 1
                    t4(i + 1, 1) = real(x(first + i*stride), kind=sp)
                end do
                associate (v => norm2(t4, dim=1))
                    r = real(v(1), kind=dp)
                end associate
            else
                allocate (t8(n, 1))
                do i = 0, n - 1
                    t8(i + 1, 1) = x(first + i*stride)
                end do
                associate (v => norm2(t8, dim=1))
                    r = v(1)
                end associate
            end if
            return
        end if
        r = 0
        scale = 1
        do i = 0, n - 1
            if (x(first + i*stride) == 0) cycle
            absx = abs(x(first + i*stride))
            if (scale < absx) then
                val = round_kind(scale/absx, k)
                if (whole) then
                    r = round_kind(1 + round_kind(r*round_kind(val*val, k), k), k)
                else
                    r = round_kind(1 + round_kind(round_kind(r*val, k)*val, k), k)
                end if
                scale = absx
            else
                val = round_kind(absx/scale, k)
                r = round_kind(r + round_kind(val*val, k), k)
            end if
        end do
        r = round_kind(scale*round_kind(sqrt(r), k), k)
    end function norm2_of

    real(dp) function round_kind(v, k)
        real(dp), intent(in) :: v
        integer, intent(in) :: k
        if (k == 4) then
            round_kind = real(real(v, kind=sp), kind=dp)
        else
            round_kind = v
        end if
    end function round_kind

    !> MATMUL of arrays a and b of the same type and kind.
    subroutine matmul_op(d, a, b, tflags)
        integer, intent(in) :: d, a, b, tflags
        integer(i8) :: n, m, p, i, j, l, one(MAX_RANK), ext(MAX_RANK), iacc
        real(dp) :: racc
        complex(dp) :: zacc
        integer :: k
        if (.not. arrs(a)%alloc) call not_allocated(a)
        if (.not. arrs(b)%alloc) call not_allocated(b)
        call require_defined(a)
        call require_defined(b)
        ! View both as matrices: a is n x m, b is m x p.
        if (btest(tflags, 0)) then
            ! (a holds the transpose of the first argument, m x n.)
            n = arrs(a)%ext(2); m = arrs(a)%ext(1)
        else if (arrs(a)%rank == 2) then
            n = arrs(a)%ext(1); m = arrs(a)%ext(2)
        else
            n = 1; m = arrs(a)%ext(1)
        end if
        if (btest(tflags, 1)) then
            ! (b holds the transpose of the second argument, p x m.)
            if (arrs(b)%ext(2) /= m) call bad_shapes()
            p = arrs(b)%ext(1)
        else if (arrs(b)%rank == 2) then
            if (arrs(b)%ext(1) /= m) call bad_shapes()
            p = arrs(b)%ext(2)
        else
            if (arrs(b)%ext(1) /= m) call bad_shapes()
            p = 1
        end if
        one = 1
        ext = 0
        if (arrs(a)%rank == 2 .and. arrs(b)%rank == 2) then
            ext(1) = n; ext(2) = p
        else if (arrs(a)%rank == 2) then
            ext(1) = n
        else
            ext(1) = p
        end if
        call arr_allocate(d, one, ext, .false.)
        k = arrs(a)%kind
        if (tflags /= 0) then
            ! MATMUL(TRANSPOSE(x), ...) or MATMUL(..., TRANSPOSE(y)), REAL(4) or
            ! REAL(8): TRANSPOSE in the call, as compiled code has it, so that
            ! gfortran's library gets the same view of x and sums alike.
            if (k == 8) then
                call matmul_t8()
            else
                call matmul_t4()
            end if
            return
        end if
        if (arrs(a)%bank == BANK_CHAR .and. k == 16) then
            ! COMPLEX(16): gfortran's own MATMUL of complex(16).
            block
                complex(qp), allocatable :: ca(:), cb2(:)
                ca = cq_values(a, n*m)
                cb2 = cq_values(b, m*p)
                if (arrs(a)%rank == 2 .and. arrs(b)%rank == 2) then
                    call cq_store(d, reshape(matmul(reshape(ca, [n, m]), reshape(cb2, [m, p])), [n*p]))
                else if (arrs(a)%rank == 2) then
                    call cq_store(d, matmul(reshape(ca, [n, m]), cb2))
                else
                    call cq_store(d, matmul(ca, reshape(cb2, [m, p])))
                end if
            end block
            return
        end if
        if (arrs(a)%bank == BANK_COMPLEX .and. k == 16) then
            ! REAL(16): gfortran's own MATMUL of real(16), as for kind 8 below.
            block
                real(qp), allocatable :: qa(:), qb(:)
                qa = transfer(arrs(a)%zv(1:n*m), 0.0_qp, n*m)
                qb = transfer(arrs(b)%zv(1:m*p), 0.0_qp, m*p)
                if (arrs(a)%rank == 2 .and. arrs(b)%rank == 2) then
                    associate (r => matmul(reshape(qa, [n, m]), reshape(qb, [m, p])))
                        arrs(d)%zv(1:n*p) = transfer(reshape(r, [n*p]), (0.0_dp, 0.0_dp), n*p)
                    end associate
                else if (arrs(a)%rank == 2) then
                    associate (r => matmul(reshape(qa, [n, m]), qb))
                        arrs(d)%zv(1:n) = transfer(r, (0.0_dp, 0.0_dp), n)
                    end associate
                else
                    associate (r => matmul(qa, reshape(qb, [m, p])))
                        arrs(d)%zv(1:p) = transfer(r, (0.0_dp, 0.0_dp), p)
                    end associate
                end if
            end block
            return
        end if
        if (arrs(a)%bank == BANK_REAL .and. (k == 4 .or. k == 8)) then
            ! gfortran's own MATMUL, called with the ranks compiled code gives
            ! it: its library sums in blocks, and on some processors with
            ! fused multiply-adds, so only it agrees to the last bit. (Each in
            ! an ASSOCIATE, which keeps gfortran from inlining it with -O, as
            ! fpm's release profile has it: inlined, it sums in another order.)
            if (k == 8) then
                if (arrs(a)%rank == 2 .and. arrs(b)%rank == 2) then
                    associate (r => matmul(reshape(arrs(a)%rv(1:n*m), [n, m]), reshape(arrs(b)%rv(1:m*p), [m, p])))
                        arrs(d)%rv(1:n*p) = reshape(r, [n*p])
                    end associate
                else if (arrs(a)%rank == 2) then
                    associate (r => matmul(reshape(arrs(a)%rv(1:n*m), [n, m]), arrs(b)%rv(1:m)))
                        arrs(d)%rv(1:n) = r
                    end associate
                else
                    associate (r => matmul(arrs(a)%rv(1:m), reshape(arrs(b)%rv(1:m*p), [m, p])))
                        arrs(d)%rv(1:p) = r
                    end associate
                end if
            else
                if (arrs(a)%rank == 2 .and. arrs(b)%rank == 2) then
                    associate (r => matmul(reshape(real(arrs(a)%rv(1:n*m), kind=sp), [n, m]), &
                                           reshape(real(arrs(b)%rv(1:m*p), kind=sp), [m, p])))
                        arrs(d)%rv(1:n*p) = real(reshape(r, [n*p]), kind=dp)
                    end associate
                else if (arrs(a)%rank == 2) then
                    associate (r => matmul(reshape(real(arrs(a)%rv(1:n*m), kind=sp), [n, m]), real(arrs(b)%rv(1:m), kind=sp)))
                        arrs(d)%rv(1:n) = real(r, kind=dp)
                    end associate
                else
                    associate (r => matmul(real(arrs(a)%rv(1:m), kind=sp), reshape(real(arrs(b)%rv(1:m*p), kind=sp), [m, p])))
                        arrs(d)%rv(1:p) = real(r, kind=dp)
                    end associate
                end if
            end if
            return
        end if
        do j = 0, p - 1
            do i = 0, n - 1
                if (arrs(a)%bank == BANK_INT) then
                    iacc = 0
                    do l = 0, m - 1
                        iacc = checked_add(iacc, checked_mul(arrs(a)%iv(i + n*l + 1), arrs(b)%iv(l + m*j + 1), k), k)
                    end do
                    arrs(d)%iv(i + n*j + 1) = iacc
                else if (arrs(a)%bank == BANK_COMPLEX) then
                    zacc = 0
                    do l = 0, m - 1
                        zacc = zround(zacc + zround(arrs(a)%zv(i + n*l + 1)*arrs(b)%zv(l + m*j + 1), k), k)
                    end do
                    arrs(d)%zv(i + n*j + 1) = zacc
                else
                    racc = 0
                    do l = 0, m - 1
                        racc = round_kind(racc + round_kind(arrs(a)%rv(i + n*l + 1)*arrs(b)%rv(l + m*j + 1), k), k)
                    end do
                    arrs(d)%rv(i + n*j + 1) = racc
                end if
            end do
        end do
    contains
        !> (The ranks of the arguments: a matrix transposed, or as it is.)
        subroutine matmul_t8()
            select case (tflags)
            case (1)
                if (arrs(b)%rank == 2) then
                    associate (r => matmul(transpose(reshape(arrs(a)%rv(1:m*n), [m, n])), &
                                           reshape(arrs(b)%rv(1:m*p), [m, p])))
                        arrs(d)%rv(1:n*p) = reshape(r, [n*p])
                    end associate
                else
                    associate (r => matmul(transpose(reshape(arrs(a)%rv(1:m*n), [m, n])), arrs(b)%rv(1:m)))
                        arrs(d)%rv(1:n) = r
                    end associate
                end if
            case (2)
                if (arrs(a)%rank == 2) then
                    associate (r => matmul(reshape(arrs(a)%rv(1:n*m), [n, m]), &
                                           transpose(reshape(arrs(b)%rv(1:p*m), [p, m]))))
                        arrs(d)%rv(1:n*p) = reshape(r, [n*p])
                    end associate
                else
                    associate (r => matmul(arrs(a)%rv(1:m), transpose(reshape(arrs(b)%rv(1:p*m), [p, m]))))
                        arrs(d)%rv(1:p) = r
                    end associate
                end if
            case default
                associate (r => matmul(transpose(reshape(arrs(a)%rv(1:m*n), [m, n])), &
                                       transpose(reshape(arrs(b)%rv(1:p*m), [p, m]))))
                    arrs(d)%rv(1:n*p) = reshape(r, [n*p])
                end associate
            end select
        end subroutine matmul_t8

        !> For matmul_op: MATMUL of REAL(4) arrays computed in single precision,
        !> with a transposed (tflags 1), b transposed (2) or both (3), as
        !> compiled code computes MATMUL(TRANSPOSE(a), b) and the others.
        subroutine matmul_t4()
            select case (tflags)
            case (1)
                if (arrs(b)%rank == 2) then
                    associate (r => matmul(transpose(reshape(real(arrs(a)%rv(1:m*n), kind=sp), [m, n])), &
                                           reshape(real(arrs(b)%rv(1:m*p), kind=sp), [m, p])))
                        arrs(d)%rv(1:n*p) = real(reshape(r, [n*p]), kind=dp)
                    end associate
                else
                    associate (r => matmul(transpose(reshape(real(arrs(a)%rv(1:m*n), kind=sp), [m, n])), &
                                           real(arrs(b)%rv(1:m), kind=sp)))
                        arrs(d)%rv(1:n) = real(r, kind=dp)
                    end associate
                end if
            case (2)
                if (arrs(a)%rank == 2) then
                    associate (r => matmul(reshape(real(arrs(a)%rv(1:n*m), kind=sp), [n, m]), &
                                           transpose(reshape(real(arrs(b)%rv(1:p*m), kind=sp), [p, m]))))
                        arrs(d)%rv(1:n*p) = real(reshape(r, [n*p]), kind=dp)
                    end associate
                else
                    associate (r => matmul(real(arrs(a)%rv(1:m), kind=sp), &
                                           transpose(reshape(real(arrs(b)%rv(1:p*m), kind=sp), [p, m]))))
                        arrs(d)%rv(1:p) = real(r, kind=dp)
                    end associate
                end if
            case default
                associate (r => matmul(transpose(reshape(real(arrs(a)%rv(1:m*n), kind=sp), [m, n])), &
                                       transpose(reshape(real(arrs(b)%rv(1:p*m), kind=sp), [p, m]))))
                    arrs(d)%rv(1:n*p) = real(reshape(r, [n*p]), kind=dp)
                end associate
            end select
        end subroutine matmul_t4

        subroutine bad_shapes()
            call fail('MATMUL arguments have shapes '//shape_str(a)//' and '//shape_str(b)//', which do not match')
        end subroutine bad_shapes
    end subroutine matmul_op

    integer(i8) function checked_add(x, y, k) result(r)
        integer(i8), intent(in) :: x, y
        integer, intent(in) :: k
        if (add_overflows(x, y, k)) then
            r = wrapped(int(x, kind=i16) + y, k)
        else
            r = x + y
        end if
    end function checked_add

    !> TRANSPOSE of rank-2 array a into d.
    subroutine transpose_op(d, a)
        integer, intent(in) :: d, a
        integer(i8) :: n, m, i, j, one(MAX_RANK), ext(MAX_RANK)
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call require_defined(a)
        n = arrs(a)%ext(1); m = arrs(a)%ext(2)
        one = 1
        ext = 0
        ext(1) = m; ext(2) = n
        call arr_allocate(d, one, ext, .false.)
        do j = 0, m - 1
            do i = 0, n - 1
                select case (arrs(a)%bank)
                case (BANK_INT); arrs(d)%iv(j + m*i + 1) = arrs(a)%iv(i + n*j + 1)
                case (BANK_REAL); arrs(d)%rv(j + m*i + 1) = arrs(a)%rv(i + n*j + 1)
                case (BANK_COMPLEX); arrs(d)%zv(j + m*i + 1) = arrs(a)%zv(i + n*j + 1)
                case (BANK_CHAR); arrs(d)%sv(j + m*i + 1)%s = arrs(a)%sv(i + n*j + 1)%s
                case default; arrs(d)%lv(j + m*i + 1) = arrs(a)%lv(i + n*j + 1)
                end select
            end do
        end do
    end subroutine transpose_op

    !> RESHAPE(a, s, pad, order) into d, whose rank is given: s, pad and order
    !> are arrays (pad and order 0 when absent).
    subroutine reshape_op(d, a, s, pad, order)
        integer, intent(in) :: d, a, s, pad, order
        integer(i8) :: one(MAX_RANK), ext(MAX_RANK), n
        integer :: dm
        if (.not. arrs(a)%alloc) call not_allocated(a)
        if (.not. arrs(s)%alloc) call not_allocated(s)
        call require_defined(a)
        call require_defined(s)
        if (arrs(s)%n /= arrs(d)%rank) &
            call fail('the SHAPE argument of RESHAPE has '//int_str(arrs(s)%n)//' elements, not '// &
                      int_str(int(arrs(d)%rank, kind=i8)))
        one = 1
        ext = 0
        n = 1
        do dm = 1, arrs(d)%rank
            if (arrs(s)%iv(dm) < 0) call fail('the SHAPE argument of RESHAPE has a negative element')
            ext(dm) = arrs(s)%iv(dm)
            n = n*ext(dm)
        end do
        if (pad /= 0) then
            if (.not. arrs(pad)%alloc) call not_allocated(pad)
            call require_defined(pad)
            if (n > arrs(a)%n .and. arrs(pad)%n == 0) call fail('the PAD argument of RESHAPE is empty')
        end if
        if (n > arrs(a)%n .and. pad == 0) call fail('RESHAPE needs '//int_str(n)//' elements but its SOURCE has '// &
                                                    int_str(arrs(a)%n))
        if (order /= 0) then
            if (.not. arrs(order)%alloc) call not_allocated(order)
            call require_defined(order)
        end if
        call arr_allocate(d, one, ext, .false.)
        if (n == 0) return
        if (pad /= 0 .or. order /= 0) then
            call reshape_general()
            return
        end if
        select case (arrs(a)%bank)
        case (BANK_INT); arrs(d)%iv(1:n) = arrs(a)%iv(1:n)
        case (BANK_REAL); arrs(d)%rv(1:n) = arrs(a)%rv(1:n)
        case (BANK_COMPLEX); arrs(d)%zv(1:n) = arrs(a)%zv(1:n)
        case (BANK_CHAR); arrs(d)%sv(1:n) = arrs(a)%sv(1:n)
        case default; arrs(d)%lv(1:n) = arrs(a)%lv(1:n)
        end select
    contains
        !> The elements of SOURCE then PAD (repeated), into the result in
        !> the subscript order ORDER(1), ORDER(2), ... (the first varying
        !> fastest).
        subroutine reshape_general()
            integer :: perm(MAX_RANK), r, q, w
            integer(i8) :: idx(MAX_RANK), kk, di, si
            logical :: seen(MAX_RANK)
            r = arrs(d)%rank
            do q = 1, r
                perm(q) = q
            end do
            if (order /= 0) then
                if (arrs(order)%n /= r) call fail('the ORDER argument of RESHAPE must have '// &
                                                  int_str(int(r, kind=i8))//' elements')
                seen = .false.
                do q = 1, r
                    w = int(arrs(order)%iv(q))
                    if (w < 1 .or. w > r) call fail('the ORDER argument of RESHAPE is not a permutation of 1 to '// &
                                                    int_str(int(r, kind=i8)))
                    if (seen(w)) call fail('the ORDER argument of RESHAPE is not a permutation of 1 to '// &
                                           int_str(int(r, kind=i8)))
                    seen(w) = .true.
                    perm(q) = w
                end do
            end if
            idx = 0
            do kk = 1, n
                di = 1
                do q = 1, r
                    di = di + idx(q)*arrs(d)%mult(q)
                end do
                if (kk <= arrs(a)%n) then
                    call copy_one(d, di, a, kk)
                else
                    si = mod(kk - arrs(a)%n - 1, arrs(pad)%n) + 1
                    call copy_one(d, di, pad, si)
                end if
                do q = 1, r
                    w = perm(q)
                    idx(w) = idx(w) + 1
                    if (idx(w) < ext(w)) exit
                    idx(w) = 0
                end do
            end do
        end subroutine reshape_general
    end subroutine reshape_op

    !> Element di of array d becomes element si of array s (1-based).
    subroutine copy_one(d, di, s, si)
        integer, intent(in) :: d, s
        integer(i8), intent(in) :: di, si
        select case (arrs(d)%bank)
        case (BANK_INT); arrs(d)%iv(di) = arrs(s)%iv(si)
        case (BANK_REAL); arrs(d)%rv(di) = arrs(s)%rv(si)
        case (BANK_COMPLEX); arrs(d)%zv(di) = arrs(s)%zv(si)
        case (BANK_CHAR); arrs(d)%sv(di)%s = arrs(s)%sv(si)%s
        case default; arrs(d)%lv(di) = arrs(s)%lv(si)
        end select
    end subroutine copy_one

    !> PACK with VECTOR: the result is padded with the remaining elements of v.
    subroutine acon_pad(d, v)
        integer, intent(in) :: d, v
        integer(i8) :: n, i
        if (.not. arrs(v)%alloc) call not_allocated(v)
        call require_defined(v)
        n = arrs(d)%n
        if (arrs(v)%n < n) call fail('the VECTOR argument of PACK has '//int_str(arrs(v)%n)// &
                                     ' elements, fewer than the '//int_str(n)//' selected')
        call acon_reserve(d, arrs(v)%n)
        do i = n + 1, arrs(v)%n
            call copy_one(d, i, v, i)
        end do
        arrs(d)%n = arrs(v)%n
        arrs(d)%ndef = arrs(v)%n
        arrs(d)%ext(1) = arrs(v)%n
    end subroutine acon_pad

    !> SPREAD(a, dim, ncopies): a new dimension dim of extent ncopies.
    subroutine spread_op(d, a, sdim, scopies)
        integer, intent(in) :: d, a, sdim, scopies
        integer(i8) :: one(MAX_RANK), ext(MAX_RANK), lstride, nouter, ncop, il, ih, j, x
        integer :: r, dm, k
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call require_defined(a)
        r = arrs(a)%rank
        x = geti(sdim)
        if (x < 1 .or. x > r + 1) call fail('DIM='//int_str(x)//' is out of range for SPREAD of an array of rank '// &
                                           int_str(int(r, kind=i8)))
        dm = int(x)
        ncop = max(geti(scopies), 0_i8)
        one = 1
        ext = 0
        k = 0
        do j = 1, r + 1
            if (j == dm) then
                ext(j) = ncop
            else
                k = k + 1
                ext(j) = arrs(a)%ext(k)
            end if
        end do
        call arr_allocate(d, one, ext, .false.)
        lstride = 1
        do k = 1, dm - 1
            lstride = lstride*arrs(a)%ext(k)
        end do
        nouter = 1
        do k = dm, r
            nouter = nouter*arrs(a)%ext(k)
        end do
        do ih = 0, nouter - 1
            do j = 0, ncop - 1
                do il = 0, lstride - 1
                    call copy_one(d, il + lstride*(j + ncop*ih) + 1, a, il + lstride*ih + 1)
                end do
            end do
        end do
    end subroutine spread_op

    !> CSHIFT or EOSHIFT of array a by the scalar shift in slot ss along the
    !> dimension in slot sd (0 = 1); EOSHIFT fills with slot sb (0 = zero,
    !> blanks or .false.).
    subroutine shift_op(op, d, a, ss, sd, sb)
        integer, intent(in) :: op, d, a, ss, sd, sb
        integer(i8) :: one(MAX_RANK), lstride, e, nouter, il, ih, j, src, dst, sh, t, line
        integer :: dm, k, sa, ba
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call require_defined(a)
        dm = 1
        if (sd /= 0) dm = dim_arg(a, sd)
        ! (An array SHIFT or BOUNDARY: an element for each line.)
        sa = shift_arr
        ba = bound_arr
        shift_arr = 0
        bound_arr = 0
        sh = 0
        if (sa == 0) sh = geti(ss)
        do k = 1, 2
            if (merge(sa, ba, k == 1) == 0) cycle
            associate (x => merge(sa, ba, k == 1))
                if (.not. arrs(x)%alloc) call not_allocated(x)
                call require_defined(x)
                if (arrs(x)%n * arrs(a)%ext(dm) /= arrs(a)%n .and. arrs(a)%n > 0) &
                    call fail('the '//trim(merge('SHIFT   ', 'BOUNDARY', k == 1))//' argument does not have the '// &
                              'shape of the array without dimension '//int_str(int(dm, kind=i8)))
            end associate
        end do
        one = 1
        call arr_allocate(d, one, arrs(a)%ext, .false.)
        lstride = arrs(a)%mult(dm)
        e = arrs(a)%ext(dm)
        nouter = 1
        do k = dm + 1, arrs(a)%rank
            nouter = nouter*arrs(a)%ext(k)
        end do
        do ih = 0, nouter - 1
            do j = 0, e - 1
                do il = 0, lstride - 1
                    dst = il + lstride*(j + e*ih) + 1
                    line = il + lstride*ih + 1
                    if (sa /= 0) sh = arrs(sa)%iv(line)
                    t = j + sh
                    if (op == OP_CSHIFT) then
                        t = modulo(t, e)
                    else if (t < 0 .or. t >= e) then
                        if (ba /= 0) then
                            call copy_one(d, dst, ba, line)
                        else
                            call set_boundary(d, dst, sb, a)
                        end if
                        cycle
                    end if
                    src = il + lstride*(t + e*ih) + 1
                    call copy_one(d, dst, a, src)
                end do
            end do
        end do
    end subroutine shift_op

    subroutine set_boundary(d, i, sb, a)
        integer, intent(in) :: d, sb, a
        integer(i8), intent(in) :: i
        select case (arrs(d)%bank)
        case (BANK_INT)
            arrs(d)%iv(i) = 0
            if (sb /= 0) arrs(d)%iv(i) = geti(sb)
        case (BANK_REAL)
            arrs(d)%rv(i) = 0
            if (sb /= 0) arrs(d)%rv(i) = getr(sb)
        case (BANK_COMPLEX)
            arrs(d)%zv(i) = 0
            if (sb /= 0) arrs(d)%zv(i) = getz(sb)
        case (BANK_CHAR)
            if (sb /= 0) then
                arrs(d)%sv(i)%s = fit(getc(sb), len(arrs(a)%sv(1)%s))
            else
                arrs(d)%sv(i)%s = repeat(' ', len(arrs(a)%sv(1)%s))
            end if
        case default
            arrs(d)%lv(i) = .false.
            if (sb /= 0) arrs(d)%lv(i) = getl(sb)
        end select
    end subroutine set_boundary

    ! ------------------------------------------------------------ array constructors
    !> An array constructor [ ... ] is built in d: OP_ACON_BEGIN empties it,
    !> OP_ACON_PUSH and OP_ACON_APPEND add a scalar or an array's elements, and
    !> OP_ACON_END fixes its extent.
    subroutine acon_begin(d)
        integer, intent(in) :: d
        integer(i8) :: one(MAX_RANK), ext(MAX_RANK)
        one = 1
        ext = 0
        call arr_allocate(d, one, ext, .false.)
    end subroutine acon_begin

    !> Make room in array constructor d for need elements (doubling its
    !> storage).
    subroutine acon_reserve(d, need)
        integer, intent(in) :: d
        integer(i8), intent(in) :: need
        integer(i8), pointer, contiguous :: itmp(:)
        real(dp), pointer, contiguous :: rtmp(:)
        logical, pointer, contiguous :: ltmp(:)
        type(string_t), pointer, contiguous :: stmp(:)
        complex(dp), pointer, contiguous :: ztmp(:)
        integer(i8) :: n
        n = arrs(d)%n
        select case (arrs(d)%bank)
        case (BANK_COMPLEX)
            if (size(arrs(d)%zv, kind=i8) >= need) return
            allocate (ztmp(max(need, 2*size(arrs(d)%zv, kind=i8))))
            ztmp(1:n) = arrs(d)%zv(1:n)
            deallocate (arrs(d)%zv)
            arrs(d)%zv => ztmp
        case (BANK_CHAR)
            if (size(arrs(d)%sv, kind=i8) >= need) return
            allocate (stmp(max(need, 2*size(arrs(d)%sv, kind=i8))))
            stmp(1:n) = arrs(d)%sv(1:n)
            deallocate (arrs(d)%sv)
            arrs(d)%sv => stmp
        case (BANK_INT)
            if (size(arrs(d)%iv, kind=i8) >= need) return
            allocate (itmp(max(need, 2*size(arrs(d)%iv, kind=i8))))
            itmp(1:n) = arrs(d)%iv(1:n)
            deallocate (arrs(d)%iv)
            arrs(d)%iv => itmp
        case (BANK_REAL)
            if (size(arrs(d)%rv, kind=i8) >= need) return
            allocate (rtmp(max(need, 2*size(arrs(d)%rv, kind=i8))))
            rtmp(1:n) = arrs(d)%rv(1:n)
            deallocate (arrs(d)%rv)
            arrs(d)%rv => rtmp
        case default
            if (size(arrs(d)%lv, kind=i8) >= need) return
            allocate (ltmp(max(need, 2*size(arrs(d)%lv, kind=i8))))
            ltmp(1:n) = arrs(d)%lv(1:n)
            deallocate (arrs(d)%lv)
            arrs(d)%lv => ltmp
        end select
    end subroutine acon_reserve

    !> Add the scalar in slot s to the array constructor in d (a CHARACTER
    !> value fitted to d's length, unless that is -1).
    subroutine acon_push(d, s)
        integer, intent(in) :: d, s
        integer(i8) :: n
        n = arrs(d)%n + 1
        call acon_reserve(d, n)
        select case (arrs(d)%bank)
        case (BANK_INT); arrs(d)%iv(n) = geti(s)
        case (BANK_REAL); arrs(d)%rv(n) = getr(s)
        case (BANK_COMPLEX); arrs(d)%zv(n) = getz(s)
        case (BANK_CHAR); arrs(d)%sv(n)%s = fit(getc(s), arrs(d)%clen)
        case default; arrs(d)%lv(n) = getl(s)
        end select
        arrs(d)%n = n
        arrs(d)%ndef = n
    end subroutine acon_push

    !> Add the elements of array a to the array constructor in d.
    subroutine acon_append(d, a)
        integer, intent(in) :: d, a
        integer(i8) :: n, m, i
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call require_defined(a)
        m = arrs(a)%n
        n = arrs(d)%n
        call acon_reserve(d, n + m)
        if (m > 0) then
            select case (arrs(d)%bank)
            case (BANK_INT); arrs(d)%iv(n + 1:n + m) = arrs(a)%iv(1:m)
            case (BANK_REAL); arrs(d)%rv(n + 1:n + m) = arrs(a)%rv(1:m)
            case (BANK_COMPLEX); arrs(d)%zv(n + 1:n + m) = arrs(a)%zv(1:m)
            case (BANK_CHAR)
                do i = 1, m
                    arrs(d)%sv(n + i)%s = fit(arrs(a)%sv(i)%s, arrs(d)%clen)
                end do
            case default; arrs(d)%lv(n + 1:n + m) = arrs(a)%lv(1:m)
            end select
        end if
        arrs(d)%n = n + m
        arrs(d)%ndef = n + m
    end subroutine acon_append

    ! ------------------------------------------------------------ recursion
    subroutine grow_call_stack()
        integer, allocatable :: tmp(:)
        if (size(call_stack) >= 1000000) call fail('procedure calls are nested more than a million deep (endless recursion?)')
        allocate (tmp(2*size(call_stack)))
        tmp(1:csp) = call_stack(1:csp)
        call move_alloc(tmp, call_stack)
    end subroutine grow_call_stack

    !> On entry to a recursive procedure: if it is already active, save its
    !> frame and give its arrays fresh, empty entries.
    subroutine frame_save(f)
        !GCC$ ATTRIBUTES NOINLINE :: frame_save
        integer, intent(in) :: f
        type(saved_frame_t), allocatable :: tmp(:)
        integer :: k, i
        if (nfs == size(fstack)) then
            allocate (tmp(2*nfs))
            do k = 1, nfs
                call move_frame(fstack(k), tmp(k))
            end do
            call move_alloc(tmp, fstack)
        end if
        nfs = nfs + 1
        fstack(nfs)%saved = fdepth(f) > 0
        if (fstack(nfs)%saved) then
            associate (fr => prog%frames(f))
                fstack(nfs)%iv = ib(fr%ilo:fr%ihi)
                fstack(nfs)%idf = idf(fr%ilo:fr%ihi)
                fstack(nfs)%rv = rb(fr%rlo:fr%rhi)
                fstack(nfs)%rdf = rdf(fr%rlo:fr%rhi)
                fstack(nfs)%lv = lb(fr%llo:fr%lhi)
                fstack(nfs)%ldf = ldf(fr%llo:fr%lhi)
                fstack(nfs)%cv = cb(fr%clo:fr%chi)
                fstack(nfs)%cdf = cdf(fr%clo:fr%chi)
                fstack(nfs)%zv = zb(fr%zlo:fr%zhi)
                fstack(nfs)%zdf = zdf(fr%zlo:fr%zhi)
                fstack(nfs)%av = arrs(fr%alo:fr%ahi)
                do i = fr%alo, fr%ahi
                    if (.not. kept_array(fr, i)) call reset_entry(i)
                end do
            end associate
        end if
        fdepth(f) = fdepth(f) + 1
    end subroutine frame_save

    !> On return: free the arrays of the finished activation and restore the
    !> frame saved on entry, if any.
    subroutine frame_restore(f)
        !GCC$ ATTRIBUTES NOINLINE :: frame_restore
        integer, intent(in) :: f
        integer :: i
        fdepth(f) = fdepth(f) - 1
        if (fstack(nfs)%saved) then
            associate (fr => prog%frames(f))
                call keep_values(fr, .true.)
                ib(fr%ilo:fr%ihi) = fstack(nfs)%iv
                idf(fr%ilo:fr%ihi) = fstack(nfs)%idf
                rb(fr%rlo:fr%rhi) = fstack(nfs)%rv
                rdf(fr%rlo:fr%rhi) = fstack(nfs)%rdf
                lb(fr%llo:fr%lhi) = fstack(nfs)%lv
                ldf(fr%llo:fr%lhi) = fstack(nfs)%ldf
                cb(fr%clo:fr%chi) = fstack(nfs)%cv
                cdf(fr%clo:fr%chi) = fstack(nfs)%cdf
                zb(fr%zlo:fr%zhi) = fstack(nfs)%zv
                zdf(fr%zlo:fr%zhi) = fstack(nfs)%zdf
                do i = fr%alo, fr%ahi
                    if (arrs(i)%alloc .and. .not. kept_array(fr, i)) call arr_free(i)
                end do
                arrs(fr%alo:fr%ahi) = fstack(nfs)%av
                call keep_values(fr, .false.)
            end associate
            deallocate (fstack(nfs)%iv, fstack(nfs)%idf, fstack(nfs)%rv, fstack(nfs)%rdf, fstack(nfs)%lv, &
                        fstack(nfs)%ldf, fstack(nfs)%cv, fstack(nfs)%cdf, fstack(nfs)%av, &
                        fstack(nfs)%zv, fstack(nfs)%zdf)
        end if
        nfs = nfs - 1
    end subroutine frame_restore

    logical function kept_array(fr, i)
        type(frame_t), intent(in) :: fr
        integer, intent(in) :: i
        kept_array = .false.
        if (.not. allocated(fr%keep_at)) return
        kept_array = any(fr%keep_bank == 0 .and. fr%keep_at == i)
    end function kept_array

    !> The SAVE variables of a frame being restored keep their current
    !> values: taken before the restore (take) and put back after it.
    subroutine keep_values(fr, take)
        type(frame_t), intent(in) :: fr
        logical, intent(in) :: take
        integer :: k, at
        integer(i8), allocatable, save :: iv(:)
        real(dp), allocatable, save :: rv(:)
        logical, allocatable, save :: lv(:), df(:)
        type(string_t), allocatable, save :: cv(:)
        complex(dp), allocatable, save :: zv(:)
        type(arr_t), allocatable, save :: av(:)
        integer :: n
        if (.not. allocated(fr%keep_at)) return
        n = size(fr%keep_at)
        if (take) then
            if (allocated(iv)) deallocate (iv, rv, lv, df, cv, zv, av)
            allocate (iv(n), rv(n), lv(n), df(n), cv(n), zv(n), av(n))
        end if
        do k = 1, n
            at = fr%keep_at(k)
            select case (fr%keep_bank(k))
            case (BANK_INT)
                if (take) then; iv(k) = ib(at); df(k) = idf(at); else; ib(at) = iv(k); idf(at) = df(k); end if
            case (BANK_REAL)
                if (take) then; rv(k) = rb(at); df(k) = rdf(at); else; rb(at) = rv(k); rdf(at) = df(k); end if
            case (BANK_LOGICAL)
                if (take) then; lv(k) = lb(at); df(k) = ldf(at); else; lb(at) = lv(k); ldf(at) = df(k); end if
            case (BANK_CHAR)
                if (take) then; cv(k) = cb(at); df(k) = cdf(at); else; cb(at) = cv(k); cdf(at) = df(k); end if
            case (BANK_COMPLEX)
                if (take) then; zv(k) = zb(at); df(k) = zdf(at); else; zb(at) = zv(k); zdf(at) = df(k); end if
            case default
                if (take) then; av(k) = arrs(at); else; arrs(at) = av(k); end if
            end select
        end do
    end subroutine keep_values

    subroutine move_frame(a, b)
        type(saved_frame_t), intent(inout) :: a, b
        b%saved = a%saved
        if (allocated(a%iv)) call move_alloc(a%iv, b%iv)
        if (allocated(a%rv)) call move_alloc(a%rv, b%rv)
        if (allocated(a%lv)) call move_alloc(a%lv, b%lv)
        if (allocated(a%cv)) call move_alloc(a%cv, b%cv)
        if (allocated(a%idf)) call move_alloc(a%idf, b%idf)
        if (allocated(a%rdf)) call move_alloc(a%rdf, b%rdf)
        if (allocated(a%ldf)) call move_alloc(a%ldf, b%ldf)
        if (allocated(a%cdf)) call move_alloc(a%cdf, b%cdf)
        if (allocated(a%av)) call move_alloc(a%av, b%av)
        if (allocated(a%zv)) call move_alloc(a%zv, b%zv)
        if (allocated(a%zdf)) call move_alloc(a%zdf, b%zdf)
    end subroutine move_frame

    !> Array entry i becomes empty (its storage is kept elsewhere).
    subroutine reset_entry(i)
        integer, intent(in) :: i
        nullify (arrs(i)%iv, arrs(i)%rv, arrs(i)%lv, arrs(i)%sv, arrs(i)%zv, arrs(i)%def)
        arrs(i)%alloc = .false.
        arrs(i)%owner = .true.
        arrs(i)%tracked = .false.
        arrs(i)%n = 0
        arrs(i)%ndef = 0
        arrs(i)%clen = prog%arrays(i)%clen
        if (arrs(i)%bank == BANK_CHAR .and. arrs(i)%kind == 16) arrs(i)%clen = 32
    end subroutine reset_entry

    ! ------------------------------------------------------------ TRANSFER
    !> The bytes of array a (each element as stored by compiled code: of its
    !> kind, LOGICAL as gfortran's 0 and 1, CHARACTER its characters) as the
    !> elements of rank-1 array d, of d's type: size_slot elements, or with
    !> one = 1 a single one, or enough to hold them all. Bytes beyond the
    !> source's are zero.
    !> OUT_OF_RANGE: the value in slot a (xk: kind, + 100 if REAL) for type
    !> mk (kind, + 100 if REAL); rs = ROUND slot or 0.
    logical function out_of_range_op(a, rs, xk, mk) result(oor)
        integer, intent(in) :: a, rs, xk, mk
        real(qp) :: v, hi
        integer(i8) :: iv
        logical :: rnd
        oor = .false.
        if (xk < 100) then
            iv = geti(a)
            if (mk < 100) then
                if (mk < 8) oor = iv > int_max(mk) .or. iv < int_min(mk)
            else
                hi = merge(real(huge(1.0_sp), kind=qp), real(huge(1.0_dp), kind=qp), mk == 104)
                oor = abs(real(iv, kind=qp)) > hi
            end if
            return
        end if
        if (ieee_is_nan(getr(a))) then
            oor = mk < 100
            return
        end if
        v = real(getr(a), kind=qp)
        if (mk >= 100) then
            ! (An infinity is a value of every REAL kind.)
            if (abs(v) > real(huge(1.0_dp), kind=qp)) return
            if (mk == 104) oor = abs(v) > real(huge(1.0_sp), kind=qp)
            return
        end if
        rnd = .false.
        if (rs /= 0) rnd = getl(rs)
        if (rnd) then
            v = anint(v)
        else
            v = aint(v)
        end if
        if (mk < 8) then
            oor = v > real(int_max(mk), kind=qp) .or. v < real(int_min(mk), kind=qp)
        else
            oor = v > real(huge(1_i8), kind=qp) .or. v < -real(huge(1_i8), kind=qp) - 1
        end if
    end function out_of_range_op

    !> BESSEL_JN(N1, N2, X) or BESSEL_YN of constant arguments, as gfortran
    !> folds them: the two orders a recurrence starts from (N2 and N2-1 for
    !> JN, going down; N1 and N1+1 for YN, going up) correctly rounded, then
    !> the recurrence in the result's precision, (2/X)*k*last1 - last2.
    subroutine bessel_fold(d, n1, n2, x, kk)
        integer, intent(in) :: d, n1, n2, kk
        real(dp), intent(in) :: x
        integer :: i, m
        logical :: jn
        real(sp) :: s1, s2, st, sx2
        real(dp) :: d1, d2, dt, dx2
        jn = mod(kk, 10) == 0
        m = n2 - n1 + 1
        if (x == 0) then
            ! (J0(0) = 1 and Jn(0) = 0; Yn(0) is -Infinity.)
            do i = 1, m
                if (jn) then
                    call put(i, merge(1.0_dp, 0.0_dp, n1 + i - 1 == 0))
                else
                    call put(i, ieee_value(1.0_dp, ieee_negative_inf))
                end if
            end do
            return
        end if
        if (kk/10 == 4) then
            s2 = real(start(merge(n2, n1, jn)), kind=sp)
            call put(merge(m, 1, jn), real(s2, kind=dp))
            if (m == 1) return
            s1 = real(start(merge(n2 - 1, n1 + 1, jn)), kind=sp)
            call put(merge(m - 1, 2, jn), real(s1, kind=dp))
            sx2 = 2.0_sp/real(x, kind=sp)
            do i = 2, m - 1
                st = sx2*real(merge(n2 - i + 1, n1 + i - 1, jn), kind=sp)
                st = st*s1
                st = st - s2
                call put(merge(m - i, i + 1, jn), real(st, kind=dp))
                s2 = s1
                s1 = st
            end do
        else
            d2 = real(start(merge(n2, n1, jn)), kind=dp)
            call put(merge(m, 1, jn), d2)
            if (m == 1) return
            d1 = real(start(merge(n2 - 1, n1 + 1, jn)), kind=dp)
            call put(merge(m - 1, 2, jn), d1)
            dx2 = 2.0_dp/x
            do i = 2, m - 1
                dt = dx2*real(merge(n2 - i + 1, n1 + i - 1, jn), kind=dp)
                dt = dt*d1
                dt = dt - d2
                call put(merge(m - i, i + 1, jn), dt)
                d2 = d1
                d1 = dt
            end do
        end if
    contains
        real(qp) function start(n) result(r)
            integer, intent(in) :: n
            if (jn) then
                r = bessel_jn(n, real(x, kind=qp))
            else
                r = bessel_yn(n, real(x, kind=qp))
            end if
        end function start

        subroutine put(i, v)
            integer, intent(in) :: i
            real(dp), intent(in) :: v
            arrs(d)%rv(i) = v
        end subroutine put
    end subroutine bessel_fold

    ! ------------------------------------------------------------ MAXLOC, MINLOC, FINDLOC with DIM=
    !> Along dimension dm of array a: for each line, the position (from 1) of
    !> the first largest (which = 1) or smallest (2) element, or of the first
    !> equal to the value (3), among those the mask keeps; the last one with
    !> BACK=.true.; 0 if none. A REAL line of NaNs only gives its first kept
    !> position, as gfortran does.
    subroutine loc_dim(d, a, dm, which)
        integer, intent(in) :: d, a, dm, which
        integer(i8) :: one(MAX_RANK), ext(MAX_RANK), lstride, e, nouter, ih, il, jj, src, best, first
        integer :: r, j, k
        logical :: better, keep
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call require_defined(a)
        r = arrs(a)%rank
        if (dm < 1 .or. dm > r) call fail('DIM='//int_str(int(dm, kind=i8))//' is out of range for an array of rank '// &
                                          int_str(int(r, kind=i8)))
        if (loc_mask /= 0) then
            if (arrs(loc_mask)%n /= arrs(a)%n) call fail('the MASK argument does not conform to the array')
        end if
        one = 1
        ext = 0
        j = 0
        do k = 1, r
            if (k /= dm) then
                j = j + 1
                ext(j) = arrs(a)%ext(k)
            end if
        end do
        call arr_allocate(d, one, ext, .false.)
        lstride = arrs(a)%mult(dm)
        e = arrs(a)%ext(dm)
        nouter = 1
        do k = dm + 1, r
            nouter = nouter*arrs(a)%ext(k)
        end do
        do ih = 0, nouter - 1
            do il = 0, lstride - 1
                best = 0
                first = 0
                do jj = 0, e - 1
                    src = il + lstride*(jj + e*ih) + 1
                    keep = .true.
                    if (loc_mask /= 0) keep = arrs(loc_mask)%lv(src)
                    if (loc_mask_scalar /= 0) keep = keep .and. getl(loc_mask_scalar)
                    if (.not. keep) cycle
                    if (first == 0) first = jj + 1
                    if (which == 3) then
                        if (equal_value(src)) then
                            best = jj + 1
                            if (.not. loc_back) exit
                        end if
                        cycle
                    end if
                    if (best == 0) then
                        better = .not. is_nan_at(src)
                    else
                        better = beats(src, il + lstride*(best - 1 + e*ih) + 1)
                    end if
                    if (better) best = jj + 1
                end do
                if (which /= 3 .and. best == 0) best = first
                arrs(d)%iv(il + lstride*ih + 1) = best
            end do
        end do
    contains
        logical function is_nan_at(i)
            integer(i8), intent(in) :: i
            is_nan_at = .false.
            if (arrs(a)%bank == BANK_REAL) is_nan_at = ieee_is_nan(arrs(a)%rv(i))
            if (arrs(a)%bank == BANK_COMPLEX) is_nan_at = ieee_is_nan(quad_at(i))
        end function is_nan_at

        !> REAL(16) element i.
        real(qp) function quad_at(i)
            integer(i8), intent(in) :: i
            quad_at = transfer(arrs(a)%zv(i), 0.0_qp)
        end function quad_at

        !> Element i is larger (MAXLOC) or smaller (MINLOC) than element b, or
        !> equal with BACK=.true.
        logical function beats(i, b)
            integer(i8), intent(in) :: i, b
            select case (arrs(a)%bank)
            case (BANK_INT)
                if (which == 1) then
                    beats = arrs(a)%iv(i) > arrs(a)%iv(b) .or. (loc_back .and. arrs(a)%iv(i) == arrs(a)%iv(b))
                else
                    beats = arrs(a)%iv(i) < arrs(a)%iv(b) .or. (loc_back .and. arrs(a)%iv(i) == arrs(a)%iv(b))
                end if
            case (BANK_REAL)
                if (which == 1) then
                    beats = arrs(a)%rv(i) > arrs(a)%rv(b) .or. (loc_back .and. arrs(a)%rv(i) == arrs(a)%rv(b))
                else
                    beats = arrs(a)%rv(i) < arrs(a)%rv(b) .or. (loc_back .and. arrs(a)%rv(i) == arrs(a)%rv(b))
                end if
            case (BANK_COMPLEX)
                ! (REAL(16).)
                if (which == 1) then
                    beats = quad_at(i) > quad_at(b) .or. (loc_back .and. quad_at(i) == quad_at(b))
                else
                    beats = quad_at(i) < quad_at(b) .or. (loc_back .and. quad_at(i) == quad_at(b))
                end if
            case default
                if (which == 1) then
                    beats = arrs(a)%sv(i)%s > arrs(a)%sv(b)%s .or. (loc_back .and. arrs(a)%sv(i)%s == arrs(a)%sv(b)%s)
                else
                    beats = arrs(a)%sv(i)%s < arrs(a)%sv(b)%s .or. (loc_back .and. arrs(a)%sv(i)%s == arrs(a)%sv(b)%s)
                end if
            end select
        end function beats

        logical function equal_value(i)
            integer(i8), intent(in) :: i
            select case (arrs(a)%bank)
            case (BANK_INT); equal_value = arrs(a)%iv(i) == geti(loc_value)
            case (BANK_REAL); equal_value = arrs(a)%rv(i) == getr(loc_value)
            case (BANK_COMPLEX)
                if (arrs(a)%kind == 16) then
                    equal_value = quad_at(i) == getq(loc_value)
                else
                    equal_value = arrs(a)%zv(i) == getz(loc_value)
                end if
            case (BANK_LOGICAL); equal_value = arrs(a)%lv(i) .eqv. getl(loc_value)
            case default; equal_value = arrs(a)%sv(i)%s == getc(loc_value)
            end select
        end function equal_value
    end subroutine loc_dim

    ! ------------------------------------------------------------ connection modes
    !> The value of mode specifier code, upper case, checked (in what).
    function mode_value(code, text, what) result(v)
        integer, intent(in) :: code
        character(*), intent(in) :: text, what
        character(len=20) :: v
        character(:), allocatable :: ok
        integer :: j
        v = adjustl(text)
        do j = 1, len(v)
            if (v(j:j) >= 'a' .and. v(j:j) <= 'z') v(j:j) = achar(iachar(v(j:j)) - 32)
        end do
        ok = mode_choices(code)
        if (index(' '//ok//' ', ' '//trim(v)//' ') == 0 .or. len_trim(v) == 0) &
            call fail(mode_name(code)//'="'//trim(text)//'" in '//what//' is not one of '//ok)
    end function mode_value

    function mode_choices(code) result(s)
        integer, intent(in) :: code
        character(:), allocatable :: s
        select case (code)
        case (IO_DECIMAL); s = 'POINT COMMA'
        case (IO_SIGN); s = 'PLUS SUPPRESS PROCESSOR_DEFINED'
        case (IO_ROUND); s = 'UP DOWN ZERO NEAREST COMPATIBLE PROCESSOR_DEFINED'
        case (IO_DELIM); s = 'APOSTROPHE QUOTE NONE'
        case (IO_PAD); s = 'YES NO'
        case (IO_BLANK); s = 'NULL ZERO'
        case default; s = 'PRINT SUPPRESS PROCESSOR_DEFINED'
        end select
    end function mode_choices

    function mode_name(code) result(s)
        integer, intent(in) :: code
        character(:), allocatable :: s
        select case (code)
        case (IO_DECIMAL); s = 'DECIMAL'
        case (IO_SIGN); s = 'SIGN'
        case (IO_ROUND); s = 'ROUND'
        case (IO_DELIM); s = 'DELIM'
        case (IO_PAD); s = 'PAD'
        case (IO_BLANK); s = 'BLANK'
        case default; s = 'LEADING_ZERO'
        end select
    end function mode_name

    function mode_default(code) result(s)
        integer, intent(in) :: code
        character(len=20) :: s
        select case (code)
        case (IO_DECIMAL); s = 'POINT'
        case (IO_DELIM); s = 'NONE'
        case (IO_PAD); s = 'YES'
        case (IO_BLANK); s = 'NULL'
        case default; s = 'PROCESSOR_DEFINED'
        end select
    end function mode_default

    !> Mode code of unit u: from its OPEN, or the default.
    function unit_mode(u, code) result(s)
        integer, intent(in) :: u, code
        character(len=20) :: s
        integer :: j
        s = mode_default(code)
        do j = 1, numodes
            if (umodes(j)%unit /= u) cycle
            if (len_trim(umodes(j)%m(code)) > 0) s = umodes(j)%m(code)
            return
        end do
    end function unit_mode

    logical function unit_mode_given(u, code)
        integer, intent(in) :: u, code
        integer :: j
        unit_mode_given = .false.
        do j = 1, numodes
            if (umodes(j)%unit == u) unit_mode_given = len_trim(umodes(j)%m(code)) > 0
        end do
    end function unit_mode_given

    ! ------------------------------------------------------------ NAMELIST
    !> WRITE of namelist group grp (its objects in nml_ents), as gfortran lays
    !> it out: "&GRP", each object as " NAME=" and its values, each value
    !> followed by "," (";" with DECIMAL="COMMA"; none after an undelimited
    !> string), equal neighbors as r*value, a new line after the fifth value
    !> group and then after every sixth, and " /". All records but the last
    !> go to the unit here; the last is the statement's.
    subroutine nml_write(grp)
        character(*), intent(in) :: grp
        character(:), allocatable :: line, t, prev, sep
        integer :: e, num, cnt
        integer(i8) :: i, n
        if (capture) call fail('a namelist WRITE to an internal file is not supported yet')
        sep = merge(';', ',', cur_comma)
        call flush_line('&'//grp)
        do e = 1, nnml
            line = ' '//nml_ents(e)%name//'='
            num = 1
            n = 1
            if (nml_ents(e)%flags == 1) then
                if (.not. arrs(nml_ents(e)%store)%alloc) call not_allocated(nml_ents(e)%store)
                call require_defined(nml_ents(e)%store)
                n = arrs(nml_ents(e)%store)%n
            end if
            cnt = 0
            prev = ''
            do i = 1, n
                t = value_text(e, i)
                if (cnt > 0 .and. t == prev) then
                    cnt = cnt + 1
                    cycle
                end if
                if (cnt > 0) call put_group(prev, cnt)
                prev = t
                cnt = 1
            end do
            if (cnt > 0) call put_group(prev, cnt)
            call flush_line(line)
        end do
        rlen = 0
        call put(' /')
    contains
        subroutine put_group(text, count)
            character(*), intent(in) :: text
            integer, intent(in) :: count
            logical :: no_sep
            no_sep = nml_ents(e)%bank == BANK_CHAR .and. nml_ents(e)%kind /= 16 .and. nml_delim == 'NONE'
            if (count > 1) then
                line = line//' '//int_str(int(count, kind=i8))//'*'//adjustl(text)
            else
                line = line//text
            end if
            if (.not. no_sep) line = line//sep
            num = num + 1
            if (num > 5) then
                if (nml_delim == 'NONE') line = line//sep
                call flush_line(line)
                line = ' '
                num = 0
            end if
        end subroutine put_group

        subroutine flush_line(text)
            character(*), intent(in) :: text
            call put_out(out_unit, text, .true.)
        end subroutine flush_line

        !> For nml_write: element i (or the scalar) of namelist object e as text.
        function value_text(e, i) result(s)
            integer, intent(in) :: e
            integer(i8), intent(in) :: i
            character(:), allocatable :: s
            integer :: st, kd
            logical :: arr
            st = nml_ents(e)%store
            kd = nml_ents(e)%kind
            arr = nml_ents(e)%flags == 1
            select case (nml_ents(e)%bank)
            case (BANK_INT)
                if (arr) then
                    s = ld_integer(arrs(st)%iv(i), kd)
                else
                    s = ld_integer(geti(st), kd)
                end if
                s = adjustl(s)
            case (BANK_REAL)
                if (arr) then
                    s = ld_real(arrs(st)%rv(i), kd)
                else
                    s = ld_real(getr(st), kd)
                end if
            case (BANK_COMPLEX)
                if (kd == 16) then
                    if (arr) then
                        s = ld_real16(transfer(arrs(st)%zv(i), 0.0_qp))
                    else
                        s = ld_real16(getq(st))
                    end if
                else if (arr) then
                    s = trim(adjustl(ld_complex(arrs(st)%zv(i), kd)))
                else
                    s = trim(adjustl(ld_complex(getz(st), kd)))
                end if
            case (BANK_LOGICAL)
                if (arr) then
                    s = ld_logical(arrs(st)%lv(i))
                else
                    s = ld_logical(getl(st))
                end if
            case default
                if (kd == 16) then
                    ! (COMPLEX(16): its bytes.)
                    if (arr) then
                        s = trim(adjustl(ld_complex16(transfer(arrs(st)%sv(i)%s, (0.0_qp, 0.0_qp)))))
                    else
                        s = trim(adjustl(ld_complex16(getcq(st))))
                    end if
                    return
                end if
                if (arr) then
                    s = arrs(st)%sv(i)%s
                else
                    s = getc(st)
                end if
                if (nml_delim /= 'NONE') then
                    block
                        character(len=20) :: saved
                        saved = cur_delim
                        cur_delim = nml_delim
                        s = delimited(s)
                        cur_delim = saved
                    end block
                end if
            end select
        end function value_text
    end subroutine nml_write

    !> READ of namelist group grp: find "&GRP", then "name = values" for its
    !> objects (an element or a section by subscripts; a component as p%c)
    !> until "/"; values as in list-directed input, filling elements in
    !> array element order; null values leave them unchanged.
    subroutine nml_read(grp)
        character(*), intent(in) :: grp
        character(:), allocatable :: d, base, subs
        integer :: st, e, k, j
        integer(i8), allocatable :: pos(:)
        logical :: found
        if (rd_failed) return
        call nml_find_group(grp, found)
        if (.not. found) then
            call read_error(-1, 'end of file: no namelist group &'//grp, 'End of file')
            return
        end if
        do
            call nml_designator(d, st)
            if (st == 0) exit
            if (st == -1) then
                call read_error(-1, 'end of file in namelist group &'//grp, 'End of file')
                return
            end if
            if (st == -2) then
                call read_error(IOSTAT_BAD_VALUE, 'namelist input for group &'//grp//' has no "=" after '// &
                                'a name')
                return
            end if
            k = index(d, '(')
            if (k > 0) then
                base = d(1:k - 1)
                subs = d(k:)
            else
                base = d
                subs = ''
            end if
            e = 0
            do j = 1, nnml
                if (lower(nml_ents(j)%name) == base) e = j
            end do
            if (e == 0 .and. len(subs) == 0) then
                ! A whole structure, p = 1, 2, "c": its components (the
                ! objects p%...) in order (F2018 13.11.3.3).
                do j = 1, nnml
                    if (index(lower(nml_ents(j)%name), base//'%') /= 1) cycle
                    e = j
                    call positions(j, '', pos)
                    if (rd_failed) return
                    do k = 1, size(pos)
                        if (.not. nml_value_ahead()) exit
                        call read_one(j, pos(k))
                        if (rd_failed) return
                    end do
                end do
                if (e /= 0) then
                    if (nml_value_ahead()) then
                        call read_error(IOSTAT_BAD_VALUE, 'too many values for the namelist object '//base)
                        return
                    end if
                    cycle
                end if
            end if
            if (e == 0) then
                call read_error(IOSTAT_BAD_VALUE, '"'//base//'" is not an object of namelist group '//grp)
                return
            end if
            call positions(e, subs, pos)
            if (rd_failed) return
            do j = 1, size(pos)
                if (.not. nml_value_ahead()) exit
                call read_one(e, pos(j))
                if (rd_failed) return
            end do
            if (nml_value_ahead()) then
                call read_error(IOSTAT_BAD_VALUE, 'too many values for the namelist object '//nml_ents(e)%name)
                return
            end if
        end do
    contains
        !> The elements (1-based, in storage) that d's subscripts name: all
        !> of an array without them; 0 for a scalar.
        subroutine positions(e, subs, pos)
            integer, intent(in) :: e
            character(*), intent(in) :: subs
            integer(i8), allocatable, intent(out) :: pos(:)
            integer :: a, r, q, np, nd, c0, c1
            integer(i8) :: lo(MAX_RANK), hi(MAX_RANK), stp(MAX_RANK), idx(MAX_RANK), off, cnt
            character(:), allocatable :: part, t
            if (nml_ents(e)%flags /= 1) then
                if (len(subs) > 0) then
                    call read_error(IOSTAT_BAD_VALUE, 'the namelist object '//nml_ents(e)%name// &
                                    ' cannot have subscripts')
                    allocate (pos(0))
                    return
                end if
                allocate (pos(1))
                pos = 0
                return
            end if
            a = nml_ents(e)%store
            if (.not. arrs(a)%alloc) call not_allocated(a)
            r = arrs(a)%rank
            do q = 1, r
                lo(q) = arrs(a)%lo(q)
                hi(q) = arrs(a)%lo(q) + arrs(a)%ext(q) - 1
                stp(q) = 1
            end do
            if (len(subs) > 0) then
                ! (lo:hi:st, ...) or single subscripts.
                t = subs(2:len(subs) - 1)//','
                nd = 0
                c0 = 1
                do q = 1, len(t)
                    if (t(q:q) /= ',') cycle
                    nd = nd + 1
                    part = t(c0:q - 1)
                    c0 = q + 1
                    if (nd > r) exit
                    call bound_part(part, lo(nd), hi(nd), stp(nd))
                end do
                if (nd /= r) then
                    call read_error(IOSTAT_BAD_VALUE, 'the namelist object '//nml_ents(e)%name//' has rank '// &
                                    int_str(int(r, kind=i8)))
                    allocate (pos(0))
                    return
                end if
                if (rd_failed) then
                    allocate (pos(0))
                    return
                end if
            end if
            cnt = 1
            do q = 1, r
                cnt = cnt*max(0_i8, (hi(q) - lo(q) + stp(q))/stp(q))
            end do
            allocate (pos(cnt))
            idx(1:r) = lo(1:r)
            do np = 1, int(cnt)
                off = 1
                do q = 1, r
                    if (idx(q) < arrs(a)%lo(q) .or. idx(q) > arrs(a)%lo(q) + arrs(a)%ext(q) - 1) then
                        call read_error(IOSTAT_BAD_VALUE, 'a subscript of the namelist object '// &
                                        nml_ents(e)%name//' is out of bounds')
                        return
                    end if
                    off = off + (idx(q) - arrs(a)%lo(q))*arrs(a)%mult(q)
                end do
                pos(np) = off
                do q = 1, r
                    idx(q) = idx(q) + stp(q)
                    if ((stp(q) > 0 .and. idx(q) <= hi(q)) .or. (stp(q) < 0 .and. idx(q) >= hi(q))) exit
                    idx(q) = lo(q)
                end do
            end do
            c1 = 0
            if (c1 < 0) continue
        end subroutine positions

        !> A subscript "i" or a triplet "lo:hi:st" (parts may be left out).
        subroutine bound_part(part, l, h, s)
            character(*), intent(in) :: part
            integer(i8), intent(inout) :: l, h, s
            integer :: k1, k2, ios
            k1 = index(part, ':')
            if (k1 == 0) then
                read (part, *, iostat=ios) l
                h = l
            else
                if (k1 > 1) read (part(1:k1 - 1), *, iostat=ios) l
                k2 = index(part(k1 + 1:), ':')
                if (k2 == 0) then
                    if (len(part) > k1) read (part(k1 + 1:), *, iostat=ios) h
                else
                    if (k2 > 1) read (part(k1 + 1:k1 + k2 - 1), *, iostat=ios) h
                    read (part(k1 + k2 + 1:), *, iostat=ios) s
                    if (s == 0) ios = 1
                end if
            end if
            if (ios /= 0) call read_error(IOSTAT_BAD_VALUE, 'bad subscript "'//part//'" in namelist input')
        end subroutine bound_part

        !> One value into element p of object e (0: the scalar).
        subroutine read_one(e, p)
            integer, intent(in) :: e
            integer(i8), intent(in) :: p
            character(:), allocatable :: text
            integer :: s
            if (p > 0) then
                call read_element(nml_ents(e)%store, p)
                return
            end if
            s = nml_ents(e)%store
            select case (nml_ents(e)%bank)
            case (BANK_INT); call read_scalar(OP_READ_INT, s, nml_ents(e)%kind)
            case (BANK_REAL); call read_scalar(OP_READ_REAL, s, nml_ents(e)%kind)
            case (BANK_LOGICAL); call read_scalar(OP_READ_LOG, s, 0)
            case (BANK_COMPLEX)
                if (nml_ents(e)%kind == 16) then
                    call read_scalar(OP_READ_REAL, s, 16)
                    return
                end if
                block
                    complex(dp) :: zv
                    rd_item = rd_item + 1
                    if (read_complex(nml_ents(e)%kind, zv)) call setz(s, zv, nml_ents(e)%kind)
                end block
            case default
                rd_item = rd_item + 1
                if (nml_ents(e)%kind == 16) then
                    ! (COMPLEX(16): its bytes.)
                    block
                        complex(qp) :: qz
                        if (read_complex16(qz)) call setcq(s, qz)
                    end block
                    return
                end if
                call read_text(len(cb(s)%s), nml_ents(e)%flags == 2, text)
                if (rd_failed) return
                if (allocated(text)) then
                    if (nml_ents(e)%flags == 2) then
                        cb(s)%s = text
                    else
                        cb(s)%s = fit(text, len(cb(s)%s))
                    end if
                    cdf(s) = .true.
                end if
            end select
        end subroutine read_one
    end subroutine nml_read

    !> OPEN of unit u: the modes it gives (others as by default).
    subroutine set_unit_modes(u)
        integer, intent(in) :: u
        integer :: j, code
        type(umode_t), allocatable :: tmp(:)
        call drop_unit_modes(u)
        if (.not. allocated(umodes)) allocate (umodes(8))
        if (numodes == size(umodes)) then
            allocate (tmp(2*numodes))
            tmp(1:numodes) = umodes(1:numodes)
            call move_alloc(tmp, umodes)
        end if
        numodes = numodes + 1
        j = numodes
        umodes(j)%unit = u
        do code = IO_MODE1, IO_MODE2
            umodes(j)%m(code) = ''
            if (io_slot(code) /= 0) umodes(j)%m(code) = mode_value(code, getc(io_slot(code)), 'OPEN')
        end do
    end subroutine set_unit_modes

    subroutine drop_unit_modes(u)
        integer, intent(in) :: u
        integer :: j
        do j = 1, numodes
            if (umodes(j)%unit /= u) cycle
            umodes(j) = umodes(numodes)
            numodes = numodes - 1
            return
        end do
    end subroutine drop_unit_modes

    !> A READ or WRITE starts on unit u (internal: an internal file): its
    !> modes, the statement's specifiers over the unit's, to the format engine
    !> and the list-directed routines.
    subroutine start_modes(u, internal)
        integer, intent(in) :: u
        logical, intent(in) :: internal
        character(len=20) :: m(IO_MODE1:IO_MODE2)
        integer :: code
        do code = IO_MODE1, IO_MODE2
            if (len_trim(pend_mode(code)) > 0) then
                m(code) = pend_mode(code)
            else if (internal) then
                m(code) = mode_default(code)
            else
                m(code) = unit_mode(u, code)
            end if
        end do
        nml_delim = 'QUOTE'
        if (len_trim(pend_mode(IO_DELIM)) > 0) then
            nml_delim = pend_mode(IO_DELIM)
        else if (.not. internal) then
            if (unit_mode_given(u, IO_DELIM)) nml_delim = m(IO_DELIM)
        end if
        cur_comma = m(IO_DECIMAL) == 'COMMA'
        pend_mode = ''
        call fmt_set_modes(pick(m(IO_SIGN), 'PLUS SP SUPPRESS SS'), &
                           pick(m(IO_ROUND), 'UP RU DOWN RD ZERO RZ NEAREST RN COMPATIBLE RC'), &
                           pick(m(IO_DECIMAL), 'COMMA DC'), pick(m(IO_BLANK), 'ZERO BZ'), &
                           pick(m(IO_LEADING_ZERO), 'PRINT LZP SUPPRESS LZS'))
        call ld_modes(m(IO_DECIMAL) == 'COMMA', m(IO_SIGN) == 'PLUS', &
                      pick(m(IO_ROUND), 'UP RU DOWN RD ZERO RZ NEAREST RN COMPATIBLE RC'))
        call ld_set_comma(m(IO_DECIMAL) == 'COMMA')
        cur_delim = m(IO_DELIM)
        in_pad_no = m(IO_PAD) == 'NO'
    contains
        !> The edit descriptor for value v in pairs "VALUE CODE ...", or ''.
        function pick(v, pairs) result(s)
            character(*), intent(in) :: v, pairs
            character(:), allocatable :: s
            integer :: k
            s = ''
            k = index(' '//pairs//' ', ' '//trim(v)//' ')
            if (k == 0) return
            s = pairs(k + len_trim(v) + 1:)
            if (index(s, ' ') > 0) s = s(1:index(s, ' ') - 1)
        end function pick
    end subroutine start_modes

    !> A CHARACTER value written with DELIM=: in quotes or apostrophes, the
    !> delimiter doubled inside.
    function delimited(t) result(s)
        character(*), intent(in) :: t
        character(:), allocatable :: s
        character :: q
        integer :: j
        q = merge('"', '''', cur_delim == 'QUOTE')
        s = q
        do j = 1, len(t)
            s = s//t(j:j)
            if (t(j:j) == q) s = s//q
        end do
        s = s//q
    end function delimited

    !> `TOKENIZE`: array d becomes the tokens of s (what = 1, padded to the
    !> longest), its separators (2), or the tokens' first (3) or last (4)
    !> positions; each character of set delimits a token.
    subroutine tokenize_op(d, s, set, what)
        integer, intent(in) :: d, what
        character(*), intent(in) :: s, set
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK), i, n, w
        integer(i8), allocatable :: first(:), last(:)
        n = 1
        do i = 1, len(s)
            if (index(set, s(i:i)) > 0) n = n + 1
        end do
        allocate (first(n), last(n))
        first(1) = 1
        w = 1
        do i = 1, len(s)
            if (index(set, s(i:i)) == 0) cycle
            last(w) = i - 1
            w = w + 1
            first(w) = i + 1
        end do
        last(n) = len(s)
        lo = 1
        ext = 0
        ext(1) = merge(n - 1, n, what == 2)
        select case (what)
        case (1); arrs(d)%clen = int(maxval(last - first + 1))
        case (2); arrs(d)%clen = 1
        end select
        if (arrs(d)%alloc) call arr_free(d)
        call arr_allocate(d, lo, ext, .false.)
        do i = 1, ext(1)
            select case (what)
            case (1); arrs(d)%sv(i)%s = fit(s(first(i):last(i)), arrs(d)%clen)
            case (2); arrs(d)%sv(i)%s = s(last(i) + 1:last(i) + 1)
            case (3); arrs(d)%iv(i) = first(i)
            case default; arrs(d)%iv(i) = last(i)
            end select
        end do
    end subroutine tokenize_op

    !> TRANSFER(a, mold): the bytes of array a's elements (as compiled code
    !> stores them) as the elements of rank-1 array d, of d's type: SIZE (in
    !> slot size_slot) elements, or one (one = 1, a scalar MOLD), or as many as
    !> the bytes fill (the last padded with zero bytes). For a CHARACTER MOLD,
    !> slot len_slot holds its length.
    subroutine transfer_op(d, a, size_slot, one, len_slot)
        integer, intent(in) :: d, a, size_slot, one, len_slot
        character(:), allocatable :: buf, chunk
        integer(i8) :: i, n, nres, esz, pos
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK)
        if (.not. arrs(a)%alloc) call not_allocated(a)
        call require_defined(a)
        buf = ''
        do i = 1, arrs(a)%n
            buf = buf//element_bytes(a, i)
        end do
        n = len(buf, kind=i8)
        esz = element_size(d)
        if (esz == 0) call fail('TRANSFER to a MOLD of zero size is not supported')
        if (size_slot /= 0) then
            nres = geti(size_slot)
            if (nres < 0) call fail('the SIZE argument of TRANSFER is negative')
        else if (one == 1) then
            nres = 1
        else
            nres = (n + esz - 1)/esz
        end if
        buf = buf//repeat(achar(0), int(max(nres*esz - n, 0_i8)))
        lo = 1
        ext = 0
        ext(1) = nres
        if (arrs(d)%bank == BANK_CHAR) arrs(d)%clen = int(esz)
        call arr_allocate(d, lo, ext, .false.)
        pos = 1
        do i = 1, nres
            chunk = buf(pos:pos + esz - 1)
            pos = pos + esz
            call store_bytes(d, i, chunk)
        end do
    contains
        integer(i8) function element_size(x) result(sz)
            integer, intent(in) :: x
            select case (arrs(x)%bank)
            case (BANK_CHAR)
                if (arrs(x)%kind == 16) then
                    ! (COMPLEX(16).)
                    sz = 32
                else
                    sz = geti(len_slot)
                end if
            case (BANK_COMPLEX)
                sz = merge(16, 2*arrs(x)%kind, arrs(x)%kind == 16)
            case default
                sz = arrs(x)%kind
            end select
        end function element_size

        !> For transfer_op: the bytes of element j of array x, as compiled code
        !> stores it.
        function element_bytes(x, j) result(b)
            integer, intent(in) :: x
            integer(i8), intent(in) :: j
            character(:), allocatable :: b
            character(len=1) :: m(1)
            select case (arrs(x)%bank)
            case (BANK_INT)
                select case (arrs(x)%kind)
                case (1); b = bytes_of(transfer(int(arrs(x)%iv(j), kind=int8), m))
                case (2); b = bytes_of(transfer(int(arrs(x)%iv(j), kind=int16), m))
                case (4); b = bytes_of(transfer(int(arrs(x)%iv(j), kind=int32), m))
                case default; b = bytes_of(transfer(arrs(x)%iv(j), m))
                end select
            case (BANK_REAL)
                if (arrs(x)%kind == 4) then
                    b = bytes_of(transfer(real(arrs(x)%rv(j), kind=sp), m))
                else
                    b = bytes_of(transfer(arrs(x)%rv(j), m))
                end if
            case (BANK_COMPLEX)
                if (arrs(x)%kind == 4) then
                    b = bytes_of(transfer(cmplx(arrs(x)%zv(j), kind=sp), m))
                else
                    b = bytes_of(transfer(arrs(x)%zv(j), m))
                end if
            case (BANK_CHAR)
                b = arrs(x)%sv(j)%s
            case default
                select case (arrs(x)%kind)
                case (1); b = bytes_of(transfer(merge(1_int8, 0_int8, arrs(x)%lv(j)), m))
                case (2); b = bytes_of(transfer(merge(1_int16, 0_int16, arrs(x)%lv(j)), m))
                case (8); b = bytes_of(transfer(merge(1_int64, 0_int64, arrs(x)%lv(j)), m))
                case default; b = bytes_of(transfer(merge(1_int32, 0_int32, arrs(x)%lv(j)), m))
                end select
            end select
        end function element_bytes

        function bytes_of(c) result(b)
            character(len=1), intent(in) :: c(:)
            character(:), allocatable :: b
            integer :: q
            allocate (character(size(c)) :: b)
            do q = 1, size(c)
                b(q:q) = c(q)
            end do
        end function bytes_of

        !> For transfer_op: bytes c as element j of array x, of its type and kind.
        subroutine store_bytes(x, j, c)
            integer, intent(in) :: x
            integer(i8), intent(in) :: j
            character(*), intent(in) :: c
            integer(int8) :: i1
            integer(int16) :: i2
            integer(int32) :: i4
            integer(int64) :: i8v
            real(sp) :: r4
            real(dp) :: r8
            complex(sp) :: z4
            complex(dp) :: z8
            select case (arrs(x)%bank)
            case (BANK_INT)
                select case (arrs(x)%kind)
                case (1); arrs(x)%iv(j) = transfer(c, i1)
                case (2); arrs(x)%iv(j) = transfer(c, i2)
                case (4); arrs(x)%iv(j) = transfer(c, i4)
                case default; arrs(x)%iv(j) = transfer(c, i8v)
                end select
            case (BANK_REAL)
                if (arrs(x)%kind == 4) then
                    arrs(x)%rv(j) = real(transfer(c, r4), kind=dp)
                else
                    arrs(x)%rv(j) = transfer(c, r8)
                end if
            case (BANK_COMPLEX)
                if (arrs(x)%kind == 4) then
                    arrs(x)%zv(j) = cmplx(transfer(c, z4), kind=dp)
                else
                    arrs(x)%zv(j) = transfer(c, z8)
                end if
            case (BANK_CHAR)
                arrs(x)%sv(j)%s = c
            case default
                ! (Any bits not zero are .true., as gfortran tests them.)
                select case (arrs(x)%kind)
                case (1); arrs(x)%lv(j) = transfer(c, i1) /= 0
                case (2); arrs(x)%lv(j) = transfer(c, i2) /= 0
                case (8); arrs(x)%lv(j) = transfer(c, i8v) /= 0
                case default; arrs(x)%lv(j) = transfer(c, i4) /= 0
                end select
            end select
        end subroutine store_bytes
    end subroutine transfer_op

    !> Array entry d takes over entry a (storage, bounds and defined flags);
    !> a becomes empty.
    !> A window (on the box of an element of an array of structures) keeps
    !> its box and version, so that unbinding it writes the result back. For
    !> MOVE_ALLOC (take), storage taken from a window's box is no longer the
    !> box's to free; an argument passed this way comes back, or is only lent.
    subroutine amove(d, a, take)
        integer, intent(in) :: d, a
        logical, intent(in) :: take
        integer :: dbox, dver, abox, aver
        dbox = arrs(d)%box
        dver = arrs(d)%ver
        abox = arrs(a)%box
        aver = arrs(a)%ver
        if (arrs(d)%alloc) call arr_free(d)
        if (take .and. abox /= 0 .and. arrs(a)%alloc .and. .not. arrs(a)%owner) then
            boxes(abox)%owner = .false.
            arrs(a)%owner = .true.
        end if
        arrs(d) = arrs(a)
        arrs(d)%box = dbox
        arrs(d)%ver = dver
        call reset_entry(a)
        arrs(a)%box = abox
        arrs(a)%ver = aver
    end subroutine amove

    !> An IOMSG= variable gets a message, fitted to its length (as in gfortran,
    !> even a deferred-length variable keeps its length).
    subroutine set_message(sl, text)
        integer, intent(in) :: sl
        character(*), intent(in) :: text
        if (.not. allocated(cb(sl)%s)) cb(sl)%s = ''
        cb(sl)%s = fit(text, len(cb(sl)%s))
        cdf(sl) = .true.
    end subroutine set_message

    ! ------------------------------------------------------------ files
    !> OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE or FLUSH, with the
    !> specifiers given by OP_IOSPEC. Units are the host's, so IOSTAT= values
    !> and messages are those of the host's runtime library.
    subroutine io_control(what)
        !GCC$ ATTRIBUTES NOINLINE :: io_control
        integer, intent(in) :: what
        character(len=1024) :: msg, nm
        character(:), allocatable :: file, status, action, position, form, access, host_access
        integer :: u, ios, num
        logical :: ex, op, seq
        ios = 0
        msg = ''
        u = 0
        if (io_slot(IO_UNIT) /= 0) u = int(geti(io_slot(IO_UNIT)))
        select case (what)
        case (IOC_OPEN, IOC_CLOSE, IOC_REWIND, IOC_BACKSPACE, IOC_ENDFILE)
            if (io_slot(IO_UNIT) /= 0) call in_forget(u)
        end select
        select case (what)
        case (IOC_OPEN)
            if (mode_reopen()) then
                ! OPEN of a preconnected unit without FILE= and the other
                ! connection specifiers: its changeable modes (PAD=, ...)
                ! change; those not given are kept (F2018 12.5.6.1).
                call reopen_modes(u)
            else
                ! FORM= and ACCESS= are passed on. A sequential unformatted file is
                ! opened as a stream, whose records sfort writes and reads.
                access = 'sequential'
                if (io_slot(IO_ACCESS) /= 0) access = lower(trim(adjustl(getc(io_slot(IO_ACCESS)))))
                if (access == 'direct') call fail('ACCESS="DIRECT" files are not supported yet')
                form = merge('unformatted', 'formatted  ', access == 'stream')
                if (io_slot(IO_FORM) /= 0) form = lower(trim(adjustl(getc(io_slot(IO_FORM)))))
                form = trim(form)
                seq = form == 'unformatted' .and. access == 'sequential'
                host_access = access
                if (seq) host_access = 'stream'
                if (io_slot(IO_NEWUNIT) == 0) call check_preconnected(u, 'open')
                status = 'unknown'
                if (io_slot(IO_STATUS) /= 0) status = getc(io_slot(IO_STATUS))
                position = 'asis'
                if (io_slot(IO_POSITION) /= 0) position = getc(io_slot(IO_POSITION))
                if (io_slot(IO_FILE) /= 0) file = getc(io_slot(IO_FILE))
                if (io_slot(IO_ACTION) /= 0) action = getc(io_slot(IO_ACTION))
                if (io_slot(IO_RECL) /= 0) then
                    ! RECL=, the maximum record length (not for a stream).
                    if (host_access == 'stream') call fail('RECL= is not allowed for a stream or a sequential '// &
                                                           'unformatted file in sfort')
                    if (.not. allocated(file)) call fail('RECL= is supported only with FILE= yet')
                    if (.not. allocated(action)) action = 'readwrite'
                    if (io_slot(IO_NEWUNIT) /= 0) then
                        open (newunit=u, file=file, status=status, action=action, position=position, form=form, &
                              access=host_access, recl=int(geti(io_slot(IO_RECL))), iostat=ios, iomsg=msg)
                        if (ios == 0) then
                            call seti(io_slot(IO_NEWUNIT), int(u, kind=i8))
                            call in_forget(u)
                        end if
                    else
                        open (unit=u, file=file, status=status, action=action, position=position, form=form, &
                              access=host_access, recl=int(geti(io_slot(IO_RECL))), iostat=ios, iomsg=msg)
                    end if
                else if (io_slot(IO_NEWUNIT) /= 0) then
                    if (allocated(file) .and. allocated(action)) then
                        open (newunit=u, file=file, status=status, action=action, position=position, form=form, &
                              access=host_access, iostat=ios, iomsg=msg)
                    else if (allocated(file)) then
                        open (newunit=u, file=file, status=status, position=position, form=form, access=host_access, &
                              iostat=ios, iomsg=msg)
                    else if (allocated(action)) then
                        open (newunit=u, status=status, action=action, position=position, form=form, &
                              access=host_access, iostat=ios, iomsg=msg)
                    else
                        open (newunit=u, status=status, position=position, form=form, access=host_access, &
                              iostat=ios, iomsg=msg)
                    end if
                    if (ios == 0) then
                        call seti(io_slot(IO_NEWUNIT), int(u, kind=i8))
                        call in_forget(u)
                    end if
                else
                    if (allocated(file) .and. allocated(action)) then
                        open (unit=u, file=file, status=status, action=action, position=position, form=form, &
                              access=host_access, iostat=ios, iomsg=msg)
                    else if (allocated(file)) then
                        open (unit=u, file=file, status=status, position=position, form=form, access=host_access, &
                              iostat=ios, iomsg=msg)
                    else if (allocated(action)) then
                        open (unit=u, status=status, action=action, position=position, form=form, &
                              access=host_access, iostat=ios, iomsg=msg)
                    else
                        open (unit=u, status=status, position=position, form=form, access=host_access, &
                              iostat=ios, iomsg=msg)
                    end if
                end if
                if (ios == 0) then
                    call seq_unit_remove(u)
                    if (seq) call seq_unit_add(u)
                    if (form == 'formatted') then
                        call set_unit_modes(u)
                    else
                        do num = IO_MODE1, IO_MODE2
                            if (io_slot(num) /= 0) call fail(mode_name(num)//'= is only for a formatted file')
                        end do
                        call drop_unit_modes(u)
                    end if
                end if
            end if
        case (IOC_CLOSE)
            call check_preconnected(u, 'close')
            call seq_unit_remove(u)
            call drop_unit_modes(u)
            if (io_slot(IO_STATUS) /= 0) then
                close (u, status=getc(io_slot(IO_STATUS)), iostat=ios, iomsg=msg)
            else
                close (u, iostat=ios, iomsg=msg)
            end if
        case (IOC_INQUIRE)
            num = -1
            nm = ''
            ex = .false.
            op = .false.
            if (io_slot(IO_FILE) /= 0) then
                inquire (file=getc(io_slot(IO_FILE)), exist=ex, opened=op, number=num, iostat=ios, iomsg=msg)
                if (ios == 0 .and. op) inquire (unit=num, name=nm, iostat=ios, iomsg=msg)
                if (ios == 0 .and. .not. op) nm = getc(io_slot(IO_FILE))
            else
                inquire (unit=u, exist=ex, opened=op, number=num, iostat=ios, iomsg=msg)
                if (ios == 0 .and. op) inquire (unit=u, name=nm, iostat=ios, iomsg=msg)
            end if
            if (ios == 0) then
                if (io_slot(IO_EXIST) /= 0) call setl(io_slot(IO_EXIST), ex)
                if (io_slot(IO_OPENED) /= 0) call setl(io_slot(IO_OPENED), op)
                if (io_slot(IO_NUMBER) /= 0) call seti(io_slot(IO_NUMBER), int(num, kind=i8))
                if (io_slot(IO_NAME) /= 0) call set_text(IO_NAME, trim(nm))
                call inquire_more()
            end if
        case (IOC_REWIND)
            rewind (u, iostat=ios, iomsg=msg)
        case (IOC_BACKSPACE)
            if (is_seq_unit(u)) then
                call seq_backspace(u, ios, msg)
            else
                backspace (u, iostat=ios, iomsg=msg)
            end if
        case (IOC_ENDFILE)
            endfile (u, iostat=ios, iomsg=msg)
        case default
            flush (u, iostat=ios, iomsg=msg)
        end select
        if (io_slot(IO_IOSTAT) /= 0) then
            call seti(io_slot(IO_IOSTAT), int(ios, kind=i8))
        else if (ios /= 0) then
            call fail(trim(msg))
        end if
        if (ios /= 0 .and. io_slot(IO_IOMSG) /= 0) call set_text(IO_IOMSG, trim(msg))
        io_slot = 0
        io_flag = 0
    contains
        !> Whether this OPEN only changes the modes of preconnected unit u.
        logical function mode_reopen() result(yes)
            yes = .false.
            if (io_slot(IO_NEWUNIT) /= 0) return
            if (u /= 0 .and. u /= 5 .and. u /= 6) return
            yes = all([io_slot(IO_FILE), io_slot(IO_ACCESS), io_slot(IO_FORM), io_slot(IO_ACTION), &
                       io_slot(IO_POSITION), io_slot(IO_RECL), io_slot(IO_STATUS)] == 0)
        end function mode_reopen
        subroutine reopen_modes(u)
            integer, intent(in) :: u
            character(len=20) :: old(IO_MODE1:IO_MODE2)
            integer :: q, j
            old = ''
            do j = 1, numodes
                if (umodes(j)%unit == u) old = umodes(j)%m
            end do
            call set_unit_modes(u)
            do q = IO_MODE1, IO_MODE2
                if (io_slot(q) == 0) umodes(numodes)%m(q) = old(q)
            end do
            ios = 0
        end subroutine reopen_modes
        subroutine check_preconnected(u, what)
            integer, intent(in) :: u
            character(*), intent(in) :: what
            if (u == 0 .or. u == 5 .or. u == 6) &
                call fail('cannot '//what//' unit '//int_str(int(u, kind=i8))//', which is preconnected')
        end subroutine check_preconnected
        !> The other INQUIRE specifiers, as the host's INQUIRE gives them (a
        !> sequential unformatted file, opened as a stream, is sequential).
        subroutine inquire_more()
            character(32) :: c(IO_ACTION:IO_STREAM)
            integer(i8) :: sz, ps, rl
            logical :: seq
            integer :: q
            c = 'UNDEFINED'
            sz = -1
            ps = -1
            rl = -1
            if (io_slot(IO_FILE) /= 0) then
                inquire (file=getc(io_slot(IO_FILE)), action=c(IO_ACTION), form=c(IO_FORM), access=c(IO_ACCESS), &
                         position=c(IO_POSITION), read=c(IO_READ), write=c(IO_WRITE), readwrite=c(IO_READWRITE), &
                         sequential=c(IO_SEQUENTIAL), direct=c(IO_DIRECT), formatted=c(IO_FORMATTED), &
                         unformatted=c(IO_UNFORMATTED), stream=c(IO_STREAM), size=sz, iostat=ios)
                seq = .false.
                if (op .and. num /= -1) seq = is_seq_unit(num)
                if (op .and. num /= -1) inquire (unit=num, pos=ps, recl=rl, iostat=ios)
            else
                inquire (unit=u, action=c(IO_ACTION), form=c(IO_FORM), access=c(IO_ACCESS), &
                         position=c(IO_POSITION), read=c(IO_READ), write=c(IO_WRITE), readwrite=c(IO_READWRITE), &
                         sequential=c(IO_SEQUENTIAL), direct=c(IO_DIRECT), formatted=c(IO_FORMATTED), &
                         unformatted=c(IO_UNFORMATTED), stream=c(IO_STREAM), size=sz, iostat=ios)
                if (op) inquire (unit=u, pos=ps, recl=rl, iostat=ios)
                seq = is_seq_unit(u)
            end if
            if (seq) then
                c(IO_ACCESS) = 'SEQUENTIAL'
                c(IO_SEQUENTIAL) = 'YES'
                c(IO_STREAM) = 'NO'
            end if
            do q = IO_ACTION, IO_STREAM
                if (q == IO_IOSTAT .or. q == IO_IOMSG .or. (q >= IO_EXIST .and. q <= IO_NAME)) cycle
                if (io_slot(q) /= 0) call set_text(q, trim(c(q)))
            end do
            ! The modes of a formatted connection (otherwise UNDEFINED).
            do q = IO_MODE1, IO_MODE2
                if (io_slot(q) == 0) cycle
                if (op .and. c(IO_FORM) == 'FORMATTED') then
                    if (io_slot(IO_FILE) /= 0) then
                        call set_text(q, trim(unit_mode(num, q)))
                    else
                        call set_text(q, trim(unit_mode(u, q)))
                    end if
                else
                    call set_text(q, 'UNDEFINED')
                end if
            end do
            if (io_slot(IO_SIZE) /= 0) call seti(io_slot(IO_SIZE), sz)
            if (io_slot(IO_POS) /= 0) call seti(io_slot(IO_POS), ps)
            if (io_slot(IO_RECL) /= 0) call seti(io_slot(IO_RECL), rl)
            call inquire_host_only(seq)
        end subroutine inquire_more

        !> NEXTREC=, NAMED=, ENCODING=, PENDING= and ASYNCHRONOUS=, as the
        !> host's INQUIRE gives them (sfort has no direct access or
        !> asynchronous transfers).
        subroutine inquire_host_only(seq)
            logical, intent(in) :: seq
            character(32) :: enc, asy
            logical :: nmd, pnd
            integer(i8) :: nr
            enc = 'UNDEFINED'
            asy = 'UNDEFINED'
            nmd = .false.
            pnd = .false.
            nr = 0
            if (io_slot(IO_FILE) /= 0) then
                inquire (file=getc(io_slot(IO_FILE)), named=nmd, encoding=enc, asynchronous=asy, nextrec=nr, &
                         iostat=ios)
                if (op .and. num /= -1) inquire (unit=num, pending=pnd, iostat=ios)
            else
                inquire (unit=u, named=nmd, encoding=enc, asynchronous=asy, pending=pnd, nextrec=nr, iostat=ios)
            end if
            ! (A sequential unformatted file is a stream to the host.)
            if (seq) enc = 'UNDEFINED'
            if (io_slot(IO_NEXTREC) /= 0) call seti(io_slot(IO_NEXTREC), nr)
            if (io_slot(IO_NAMED) /= 0) call setl(io_slot(IO_NAMED), nmd)
            if (io_slot(IO_PENDING) /= 0) call setl(io_slot(IO_PENDING), pnd)
            if (io_slot(IO_ENCODING) /= 0) call set_text(IO_ENCODING, trim(enc))
            if (io_slot(IO_ASYNCHRONOUS) /= 0) call set_text(IO_ASYNCHRONOUS, trim(asy))
        end subroutine inquire_host_only

        subroutine set_text(spec, text)
            integer, intent(in) :: spec
            character(*), intent(in) :: text
            integer :: sl
            sl = io_slot(spec)
            ! As in gfortran, even a deferred-length variable keeps its length.
            cb(sl)%s = fit(text, len(cb(sl)%s))
            cdf(sl) = .true.
        end subroutine set_text
    end subroutine io_control

    !> Intrinsic assignment d = a of allocatable arrays (components): d becomes
    !> unallocated if a is, and otherwise takes a's shape (and bounds, unless
    !> the shapes already agree), values and defined flags.
    subroutine assign_alloc(d, a)
        !GCC$ ATTRIBUTES NOINLINE :: assign_alloc
        integer, intent(in) :: d, a
        integer :: r
        if (d == a) return
        if (.not. arrs(a)%alloc) then
            if (arrs(d)%alloc) call arr_free(d)
            return
        end if
        r = arrs(a)%rank
        if (arrs(d)%alloc) then
            if (any(arrs(d)%ext(1:r) /= arrs(a)%ext(1:r))) then
                call arr_allocate(d, arrs(a)%lo, arrs(a)%ext, .true.)
            end if
        else
            call arr_allocate(d, arrs(a)%lo, arrs(a)%ext, .true.)
        end if
        call copy_elements(a, d)
        ! Undefined elements (of a partly filled buffer) stay undefined.
        if (arrs(a)%tracked .and. arrs(a)%ndef < arrs(a)%n) then
            if (.not. associated(arrs(d)%def)) allocate (arrs(d)%def(arrs(d)%n))
            arrs(d)%def(1:arrs(a)%n) = arrs(a)%def(1:arrs(a)%n)
            arrs(d)%ndef = arrs(a)%ndef
            arrs(d)%tracked = .true.
        else
            call mark_all_defined(d)
        end if
    end subroutine assign_alloc

    ! ------------------------------------------------------------ input
    !> The READ operations (OP_READ_BEGIN to OP_READ_OPTS, OP_READ_COMPLEX):
    !> the start of a READ statement, one item, an array, and its end, with
    !> IOSTAT=, IOMSG=, SIZE= and nonadvancing input. Unformatted READs go to
    !> unf_read_op.
    subroutine read_op(op, d, a, b, c, k)
        !GCC$ ATTRIBUTES NOINLINE :: read_op
        integer, intent(in) :: op, d, a, b, c, k
        character(:), allocatable :: msg, text
        integer :: at
        integer(i8) :: i
        if (rd_unf .and. op /= OP_READ_BEGIN .and. op /= OP_READ_OPTS) then
            call unf_read_op(op, d, a, k)
            return
        end if
        select case (op)
        case (OP_READ_BEGIN)
            ! a = format number or b = CHARACTER slot with the format (neither
            ! for list-directed input); c = CHARACTER slot of an internal READ,
            ! or minus the CHARACTER array whose elements are its records (0
            ! for a unit); d = slot of the unit (0 for standard input);
            ! k = IOSTAT= slot or 0
            if (reading) call fail('a READ cannot start while another READ statement is in progress')
            rd_nested = printing
            if (printing) then
                if (c /= 0) then
                    call push_print(-huge(1), .true.)
                else if (d /= 0) then
                    call push_print(int(geti(d)), .false.)
                else
                    call push_print(5, .false.)
                end if
            end if
            reading = .true.
            in_noadv = rd_noadv
            rd_eor = .false.
            rd_iostat = k
            rd_code = 0
            rd_failed = .false.
            rd_item = 0
            text = ''
            if (c > 0) text = getc(c)
            rd_unit = 5
            if (d /= 0) rd_unit = int(geti(d))
            if (rd_unit == 6 .or. rd_unit == 0) call fail('cannot read from unit '//int_str(int(rd_unit, kind=i8))// &
                                                       ', which is for output')
            rd_unf = a == -1
            if (pend_pos /= 0 .and. (.not. rd_unf .or. c /= 0)) then
                pend_pos = 0
                call fail('POS= is supported only in an unformatted READ from a stream')
            end if
            if (rd_unf) then
                call unf_read_begin()
                return
            end if
            if (c < 0) then
                call in_begin(.true., array_records(-c), rd_unit, element_len(-c))
            else
                call in_begin(c /= 0, text, rd_unit)
            end if
            rd_formatted = a /= 0 .or. b /= 0
            if (a /= 0) then
                call check_commas(prog%formats(a))
                call fmt_in_begin(prog%formats(a))
            else if (b /= 0) then
                call parse_format(getc(b), run_format, msg, at)
                if (len(msg) > 0) call fail('invalid format "'//trim(getc(b))//'": '//msg)
                call check_commas(run_format)
                call fmt_in_begin(run_format)
            else
                call ld_begin()
            end if
            if (c /= 0) then
                call start_modes(-huge(1), .true.)
            else
                call start_modes(rd_unit, .false.)
            end if
            if (in_eof) then
                if (c /= 0) then
                    call read_error(-1, 'end of file in an internal READ', 'End of file')
                else if (in_ios /= 0) then
                    call read_error(in_ios, in_msg)
                else if (rd_unit == 5) then
                    call read_error(-1, 'end of file on standard input', 'End of file')
                else
                    call read_error(-1, 'end of file on unit '//int_str(int(rd_unit, kind=i8)), 'End of file')
                end if
            end if
        case (OP_READ_OPTS)
            ! a = 1 for ADVANCE='NO', b = SIZE= slot or 0, c = IOMSG= slot or
            ! 0, d = slot of an ADVANCE= value that is not a constant, or 0
            rd_noadv = a == 1
            if (d /= 0) rd_noadv = advance_no(d)
            rd_size = b
            rd_iomsg = c
        case (OP_READ_INT, OP_READ_REAL, OP_READ_LOG)
            call read_scalar(op, d, k)
        case (OP_READ_COMPLEX)
            block
                complex(dp) :: zv
                complex(qp) :: qz
                call check_eor()
                if (rd_failed) return
                rd_item = rd_item + 1
                if (k == 16) then
                    if (read_complex16(qz)) call setcq(d, qz)
                else
                    if (read_complex(k, zv)) call setz(d, zv, k)
                end if
            end block
        case (OP_READ_CHAR)
            call check_eor()
            if (rd_failed) return
            rd_item = rd_item + 1
            call read_text(len(cb(d)%s), b == 0, text)
            if (rd_failed) return
            if (allocated(text)) then
                if (b == 0) then
                    cb(d)%s = text
                else
                    cb(d)%s = fit(text, len(cb(d)%s))
                end if
                cdf(d) = .true.
            end if
        case (OP_READ_ARRAY)
            if (.not. arrs(a)%alloc) call not_allocated(a)
            do i = 1, arrs(a)%n
                call check_eor()
                if (rd_failed) exit
                call read_element(a, i)
            end do
        case (OP_READ_END)
            if (rd_formatted .and. .not. rd_failed .and. .not. rd_noadv) call fmt_in_end()
            call check_eor()
            if (rd_size /= 0) call seti(rd_size, int(in_size, kind=i8))
            if (rd_noadv .and. .not. rd_failed) call in_keep()
            rd_noadv = .false.
            rd_size = 0
            in_noadv = .false.
            if (rd_iostat /= 0) call seti(rd_iostat, int(rd_code, kind=i8))
            if (rd_iomsg /= 0 .and. rd_code /= 0) call set_message(rd_iomsg, rd_gmsg)
            rd_iomsg = 0
            call in_end()
            reading = .false.
            if (rd_nested) call pop_print()
        end select
    end subroutine read_op

    !> A host conversion message, with the item number of a list-directed READ
    !> (the host read a single item).
    function host_message(hm, list) result(r)
        character(*), intent(in) :: hm
        logical, intent(in) :: list
        character(:), allocatable :: r
        integer :: at
        r = trim(hm)
        if (.not. list) return
        at = index(r, 'item 1')
        if (at > 0) r = r(1:at + 4)//int_str(int(rd_item, kind=i8))//r(at + 6:)
    end function host_message

    !> A field of the previous item ran past the end of the record (of a
    !> non-advancing READ): the end-of-record condition, after that item was
    !> stored, ends the statement.
    subroutine check_eor()
        if (.not. rd_eor) return
        rd_eor = .false.
        if (rd_failed) return
        if (rd_unit == 5) then
            call read_error(-2, 'end of record on standard input', 'End of record')
        else
            call read_error(-2, 'end of record on unit '//int_str(int(rd_unit, kind=i8)), 'End of record')
        end if
    end subroutine check_eor

    !> An input error: with IOSTAT= the statement stops and reports code;
    !> otherwise the program stops.
    subroutine read_error(code, msg, gmsg)
        integer, intent(in) :: code
        character(*), intent(in) :: msg
        ! The message for IOMSG=, as gfortran gives it (msg when absent).
        character(*), intent(in), optional :: gmsg
        rd_msg = msg
        if (present(gmsg)) then
            rd_gmsg = gmsg
        else
            rd_gmsg = msg
        end if
        if (rd_iostat == 0) then
            reading = .false.
            call fail(msg)
        end if
        rd_failed = .true.
        rd_code = code
    end subroutine read_error

    !> The text of the next value, for an item of kind what ('I', 'R', 'L'
    !> or 'C' of length clen). text is unallocated for a null value, which
    !> leaves the item unchanged; hfmt is the format to convert it with.
    subroutine next_input(what, clen, text, hfmt, quoted)
        character, intent(in) :: what
        integer, intent(in) :: clen
        character(:), allocatable, intent(out) :: text, hfmt
        logical, intent(out) :: quoted
        character(:), allocatable :: tok
        integer :: status
        quoted = .false.
        if (rd_formatted) then
            call fmt_in_field(what, clen, tok, hfmt)
            if (in_eor) rd_eor = .true.
            if (len(fmt_error) > 0) then
                if (fmt_error == 'end of file') then
                    call read_error(-1, 'end of file reading input item '//int_str(int(rd_item, kind=i8)), 'End of file')
                else
                    call read_error(IOSTAT_BAD_VALUE, fmt_error)
                end if
                return
            end if
            text = tok
            return
        end if
        hfmt = '*'
        call ld_next(tok, quoted, status)
        select case (status)
        case (LD_VALUE)
            ! (As gfortran: with DECIMAL='POINT', a ";" by itself after the
            ! first item is a null value, leaving its item unchanged.)
            if (.not. quoted .and. .not. cur_comma .and. rd_item > 1) then
                if (tok == ';') return
            end if
            text = tok
        case (LD_EOF); call read_error(-1, 'end of file reading input item '//int_str(int(rd_item, kind=i8)), 'End of file')
        end select
    end subroutine next_input

    subroutine read_scalar(op, d, k)
        integer, intent(in) :: op, d, k
        character(:), allocatable :: text, hfmt
        logical :: quoted, lv
        integer(i8) :: iv
        real(dp) :: rv
        real(qp) :: qv
        call check_eor()
        if (rd_failed) return
        rd_item = rd_item + 1
        select case (op)
        case (OP_READ_INT)
            call next_input('I', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (convert_int(text, hfmt, quoted, k, iv)) call seti(d, iv)
        case (OP_READ_REAL)
            call next_input('R', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (k == 16) then
                if (convert_real(text, hfmt, quoted, k, rv, qv)) call setq(d, qv)
            else
                if (convert_real(text, hfmt, quoted, k, rv)) call setr(d, rv, k)
            end if
        case default
            call next_input('L', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (convert_logical(text, hfmt, quoted, lv)) call setl(d, lv)
        end select
    end subroutine read_scalar

    !> READ one value into element i of array a, of its type (formatted or
    !> list-directed).
    subroutine read_element(a, i)
        integer, intent(in) :: a
        integer(i8), intent(in) :: i
        character(:), allocatable :: text, hfmt
        logical :: quoted, lv
        integer(i8) :: iv
        real(dp) :: rv
        integer :: n
        rd_item = rd_item + 1
        select case (arrs(a)%bank)
        case (BANK_INT)
            call next_input('I', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (.not. convert_int(text, hfmt, quoted, arrs(a)%kind, iv)) return
            arrs(a)%iv(i) = iv
        case (BANK_REAL)
            call next_input('R', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (.not. convert_real(text, hfmt, quoted, arrs(a)%kind, rv)) return
            arrs(a)%rv(i) = rv
        case (BANK_LOGICAL)
            call next_input('L', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (.not. convert_logical(text, hfmt, quoted, lv)) return
            arrs(a)%lv(i) = lv
        case (BANK_COMPLEX)
            if (arrs(a)%kind == 16) then
                call next_input('R', 0, text, hfmt, quoted)
                if (rd_failed .or. .not. allocated(text)) return
                block
                    real(qp) :: qv
                    if (.not. convert_real(text, hfmt, quoted, 16, rv, qv)) return
                    arrs(a)%zv(i) = transfer(qv, (0.0_dp, 0.0_dp))
                end block
                if (arrs(a)%tracked) call mark_defined(a, i)
                return
            end if
            block
                complex(dp) :: zv
                zv = arrs(a)%zv(i)
                if (.not. read_complex(arrs(a)%kind, zv)) return
                arrs(a)%zv(i) = zv
            end block
        case default
            if (arrs(a)%kind == 16) then
                ! (COMPLEX(16): its bytes.)
                block
                    complex(qp) :: qz
                    if (.not. read_complex16(qz)) return
                    arrs(a)%sv(i)%s = cq_bytes(qz)
                end block
                if (arrs(a)%tracked) call mark_defined(a, i)
                return
            end if
            n = arrs(a)%clen
            if (n < 0) n = len(arrs(a)%sv(i)%s)
            call read_text(n, arrs(a)%clen < 0, text)
            if (rd_failed .or. .not. allocated(text)) return
            ! (An element of deferred length keeps its length, as READ does not
            ! allocate: its value is padded or cut to it.)
            arrs(a)%sv(i)%s = fit_element(text, a, i)
        end select
        if (arrs(a)%tracked) call mark_defined(a, i)
    end subroutine read_element

    !> CHARACTER input for a variable of length n: a list-directed value is
    !> the string itself; a field of width w > n gives its last n characters.
    subroutine read_text(n, deferred, text)
        integer, intent(in) :: n
        logical, intent(in) :: deferred
        character(:), allocatable, intent(out) :: text
        character(:), allocatable :: raw, hfmt
        logical :: quoted
        call next_input('C', n, raw, hfmt, quoted)
        if (rd_failed .or. .not. allocated(raw)) return
        if (rd_formatted .and. .not. deferred .and. len(raw) > n) then
            text = raw(len(raw) - n + 1:)
        else
            text = raw
        end if
    end subroutine read_text

    !> One COMPLEX item: list-directed, the value (re, im); formatted, two REAL
    !> fields. False for a null value or an error (v is then unchanged).
    !> A COMPLEX(16) input item, as read_complex reads the other kinds.
    logical function read_complex16(v) result(ok)
        complex(qp), intent(out) :: v
        character(:), allocatable :: text, hfmt
        character(len=200) :: hm
        logical :: quoted
        real(dp) :: rv
        real(qp) :: re, im
        integer :: ios
        ok = .false.
        v = 0
        if (rd_formatted) then
            call next_input('R', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (.not. convert_real(text, hfmt, quoted, 16, rv, re)) return
            call next_input('R', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (.not. convert_real(text, hfmt, quoted, 16, rv, im)) return
            v = cmplx(re, im, kind=qp)
            ok = .true.
            return
        end if
        call next_input('R', 0, text, hfmt, quoted)
        if (rd_failed .or. .not. allocated(text)) return
        ios = 1
        hm = ''
        if (.not. quoted) read (text, *, iostat=ios, iomsg=hm) v
        ok = ios == 0
        if (.not. ok) then
            if (quoted .or. len_trim(hm) == 0) hm = 'Bad complex value in item 1 of list input'
            call read_error(IOSTAT_BAD_VALUE, 'bad COMPLEX value "'//trim(text)//'" for input item '// &
                            int_str(int(rd_item, kind=i8)), host_message(hm, .true.))
        end if
    end function read_complex16

    logical function read_complex(k, v) result(ok)
        integer, intent(in) :: k
        complex(dp), intent(inout) :: v
        character(:), allocatable :: text, hfmt
        character(len=200) :: hm
        logical :: quoted
        real(dp) :: re, im
        complex(sp) :: vs
        integer :: ios
        ok = .false.
        if (rd_formatted) then
            re = real(v, kind=dp)
            im = aimag(v)
            call next_input('R', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (.not. convert_real(text, hfmt, quoted, k, re)) return
            call next_input('R', 0, text, hfmt, quoted)
            if (rd_failed .or. .not. allocated(text)) return
            if (.not. convert_real(text, hfmt, quoted, k, im)) return
            v = cmplx(re, im, kind=dp)
            ok = .true.
            return
        end if
        call next_input('R', 0, text, hfmt, quoted)
        if (rd_failed .or. .not. allocated(text)) return
        ios = 1
        hm = ''
        if (.not. quoted) then
            if (k == 4) then
                read (text, *, iostat=ios, iomsg=hm) vs
                if (ios == 0) v = cmplx(vs, kind=dp)
            else
                read (text, *, iostat=ios, iomsg=hm) v
            end if
        end if
        ok = ios == 0
        if (.not. ok) then
            if (quoted .or. len_trim(hm) == 0) hm = 'Bad complex value in item 1 of list input'
            call read_error(IOSTAT_BAD_VALUE, 'bad COMPLEX value "'//trim(text)//'" for input item '// &
                            int_str(int(rd_item, kind=i8)), host_message(hm, .true.))
        end if
    end function read_complex

    !> Input text as an INTEGER of kind k (hfmt: the edit descriptor, or '' for
    !> list-directed input); false, with the READ's error set, if it is not one.
    logical function convert_int(text, hfmt, quoted, k, v) result(ok)
        character(*), intent(in) :: text, hfmt
        logical, intent(in) :: quoted
        integer, intent(in) :: k
        integer(i8), intent(out) :: v
        integer(i4) :: v4
        integer(int8) :: v1
        integer(int16) :: v2
        integer :: ios
        character(len=200) :: hm
        ios = 1
        v = 0
        if (.not. quoted) then
            if (k == 1) then
                if (hfmt == '*') then
                    read (text, *, iostat=ios, iomsg=hm) v1
                else
                    read (text, hfmt, iostat=ios, iomsg=hm) v1
                end if
                v = v1
            else if (k == 2) then
                if (hfmt == '*') then
                    read (text, *, iostat=ios, iomsg=hm) v2
                else
                    read (text, hfmt, iostat=ios, iomsg=hm) v2
                end if
                v = v2
            else if (k == 4) then
                if (hfmt == '*') then
                    read (text, *, iostat=ios, iomsg=hm) v4
                else
                    read (text, hfmt, iostat=ios, iomsg=hm) v4
                end if
                v = v4
            else
                if (hfmt == '*') then
                    read (text, *, iostat=ios, iomsg=hm) v
                else
                    read (text, hfmt, iostat=ios, iomsg=hm) v
                end if
            end if
        end if
        ok = ios == 0
        if (.not. ok) then
            if (quoted) then
                hm = 'Bad integer for item '//int_str(int(rd_item, kind=i8))//' in list input'
            else
                hm = host_message(hm, hfmt == '*')
            end if
            call read_error(IOSTAT_BAD_VALUE, 'bad INTEGER value "'//trim(text)//'" for input item '// &
                                      int_str(int(rd_item, kind=i8)), trim(hm))
        end if
    end function convert_int

    !> Input text as a REAL of kind k (hfmt: the edit descriptor, or '' for
    !> list-directed input); false, with the READ's error set, if it is not one.
    logical function convert_real(text, hfmt, quoted, k, v, vq) result(ok)
        character(*), intent(in) :: text, hfmt
        logical, intent(in) :: quoted
        integer, intent(in) :: k
        real(dp), intent(out) :: v
        !> The value of kind 16, read when k = 16.
        real(qp), intent(out), optional :: vq
        real(sp) :: v4
        integer :: ios
        character(len=200) :: hm
        ios = 1
        v = 0
        if (.not. quoted) then
            if (k == 16) then
                if (hfmt == '*') then
                    read (text, *, iostat=ios, iomsg=hm) vq
                else
                    read (text, hfmt, iostat=ios, iomsg=hm) vq
                end if
            else if (k == 4) then
                if (hfmt == '*') then
                    read (text, *, iostat=ios, iomsg=hm) v4
                else
                    read (text, hfmt, iostat=ios, iomsg=hm) v4
                end if
                v = real(v4, kind=dp)
            else
                if (hfmt == '*') then
                    read (text, *, iostat=ios, iomsg=hm) v
                else
                    read (text, hfmt, iostat=ios, iomsg=hm) v
                end if
            end if
        end if
        ok = ios == 0
        if (.not. ok) then
            if (quoted) then
                hm = 'Bad real number in item '//int_str(int(rd_item, kind=i8))//' of list input'
            else
                hm = host_message(hm, hfmt == '*')
            end if
            call read_error(IOSTAT_BAD_VALUE, 'bad REAL value "'//trim(text)//'" for input item '// &
                                      int_str(int(rd_item, kind=i8)), trim(hm))
        end if
    end function convert_real

    logical function convert_logical(text, hfmt, quoted, v) result(ok)
        character(*), intent(in) :: text, hfmt
        logical, intent(in) :: quoted
        logical, intent(out) :: v
        integer :: ios
        character(len=200) :: hm
        ios = 1
        v = .false.
        if (.not. quoted) then
            if (hfmt == '*') then
                read (text, *, iostat=ios, iomsg=hm) v
            else
                read (text, hfmt, iostat=ios, iomsg=hm) v
            end if
        end if
        ok = ios == 0
        if (.not. ok) then
            if (quoted) then
                hm = 'Bad logical value while reading item '//int_str(int(rd_item, kind=i8))
            else
                hm = host_message(hm, hfmt == '*')
            end if
            call read_error(IOSTAT_BAD_VALUE, 'bad LOGICAL value "'//trim(text)//'" for input item '// &
                                      int_str(int(rd_item, kind=i8)), trim(hm))
        end if
    end function convert_logical

    ! ------------------------------------------------------------ CHARACTER
    !> Value s made exactly n characters long (padded with blanks or
    !> truncated), or s itself when n < 0.
    !> s fitted to element off of CHARACTER array a, which it replaces in a
    !> section: to the array's length, or for one of deferred length, whose
    !> elements all have one length, to that of the element.
    function fit_element(s, a, off) result(r)
        character(*), intent(in) :: s
        integer, intent(in) :: a
        integer(i8), intent(in) :: off
        character(:), allocatable :: r
        if (arrs(a)%clen < 0 .and. allocated(arrs(a)%sv(off)%s)) then
            r = fit(s, len(arrs(a)%sv(off)%s))
        else
            r = fit(s, arrs(a)%clen)
        end if
    end function fit_element

    function fit(s, n) result(r)
        character(*), intent(in) :: s
        integer, intent(in) :: n
        character(:), allocatable :: r
        ! (Assigning s to a deferred-length r would reallocate r to len(s).)
        if (n < 0) then
            r = s
        else if (n >= len(s)) then
            r = s//repeat(' ', n - len(s))
        else
            r = s(1:n)
        end if
    end function fit

    function cname_of(s) result(nm)
        integer, intent(in) :: s
        character(:), allocatable :: nm
        nm = prog%cname(s)%s
        if (len(nm) == 0) nm = '(value)'
    end function cname_of

    !> Substring bounds i:j of a string of length n: an empty substring has any
    !> bounds; otherwise 1 <= i <= j <= n.
    subroutine substring_bounds(si, sj, n, s, i, j)
        integer, intent(in) :: si, sj, n, s
        integer, intent(out) :: i, j
        integer(i8) :: x
        i = 1
        j = n
        if (si /= 0) then
            x = geti(si)
            if (x < -huge(i) .or. x > huge(i)) call fail('substring bound '//int_str(x)//' is out of range')
            i = int(x)
        end if
        if (sj /= 0) then
            x = geti(sj)
            if (x < -huge(j) .or. x > huge(j)) call fail('substring bound '//int_str(x)//' is out of range')
            j = int(x)
        end if
        if (i <= j .and. (i < 1 .or. j > n)) &
            call fail('substring ('//int_str(int(i, kind=i8))//':'//int_str(int(j, kind=i8))//') is outside "'// &
                      cname_of(s)//'", which has length '//int_str(int(n, kind=i8)))
    end subroutine substring_bounds

    !> The CHARACTER operations (OP_CMOV to OP_ACLEN): moves, assignment with
    !> the variable's length, concatenation, comparison, substrings, the
    !> intrinsic functions, and array element lengths.
    subroutine char_op(op, d, a, b, c, k)
        !GCC$ ATTRIBUTES NOINLINE :: char_op
        integer, intent(in) :: op, d, a, b, c, k
        integer :: i, j, n
        integer(i8) :: x
        character(:), allocatable :: s, t
        select case (op)
        case (OP_CMOV)
            ! d = a, CHARACTER (d takes a's length)
            cb(d)%s = getc(a)
            cdf(d) = .true.
        case (OP_CSET)
            ! b = 1: keep the length of d (pad or truncate); 0: take a's length
            s = getc(a)
            if (b >= 1) then
                cb(d)%s = fit(s, len(cb(d)%s))
            else
                cb(d)%s = s
            end if
            cdf(d) = .true.
        case (OP_CINIT)
            ! d gets a length from slot a, as blanks, still undefined
            x = geti(a)
            cb(d)%s = repeat(' ', int(max(x, 0_i8)))
            cdf(d) = .false.
        case (OP_CCAT)
            ! d = a // b
            s = getc(a)
            t = getc(b)
            cb(d)%s = s//t
            cdf(d) = .true.
        case (OP_CCMP)
            ! LOGICAL d = a op b, op by c: 1 ==, 2 /=, 3 <, 4 <=, 5 >, 6 >=
            s = getc(a)
            t = getc(b)
            select case (c)
            case (1); lb(d) = s == t
            case (2); lb(d) = s /= t
            case (3); lb(d) = s < t
            case (4); lb(d) = s <= t
            case (5); lb(d) = s > t
            case default; lb(d) = s >= t
            end select
            ldf(d) = .true.
        case (OP_SUBSTR)
            ! d = a(i:j); b, c = slots of i and j or 0
            s = getc(a)
            call substring_bounds(b, c, len(s), a, i, j)
            if (i > j) then
                cb(d)%s = ''
            else
                cb(d)%s = s(i:j)
            end if
            cdf(d) = .true.
        case (OP_CSETSUB)
            ! d(i:j) = a; b, c = slots of i and j or 0
            s = getc(a)
            n = len(cb(d)%s)
            call substring_bounds(b, c, n, d, i, j)
            if (i <= j) cb(d)%s(i:j) = s
            cdf(d) = .true.
        case (OP_CFUNC)
            ! d = CHARACTER intrinsic c (a CF_ code) of a and b; k = BACK slot or 0
            call char_function(c, d, a, b, k)
        case (OP_ALEN)
            ! d = element length of CHARACTER array a (an unallocated one's
            ! too, unless its length is deferred)
            if (.not. arrs(a)%alloc .and. arrs(a)%clen < 0) call not_allocated(a)
            ib(d) = element_len(a)
            idf(d) = .true.
        case (OP_ACLEN)
            ! The element length of array d becomes the value in slot a; k = 1:
            ! d has deferred length, so each element (undefined) gets that
            ! length and d keeps clen < 0, for a later assignment to change.
            x = geti(a)
            if (k == 1) then
                do i = 1, int(arrs(d)%n)
                    arrs(d)%sv(i)%s = repeat(' ', int(max(x, 0_i8)))
                end do
                arrs(d)%zlen = int(max(x, 0_i8))
            else
                arrs(d)%clen = int(max(x, 0_i8))
            end if
        end select
    end subroutine char_op

    !> CHARACTER intrinsic f with arguments in slots a and b (and the BACK
    !> logical in slot e, or 0); the result goes to slot d.
    subroutine char_function(f, d, a, b, e)
        integer, intent(in) :: f, d, a, b, e
        character(:), allocatable :: s, t
        logical :: back
        integer :: j
        integer(i8) :: x
        select case (f)
        case (CF_ACHAR, CF_CHAR)
            x = geti(a)
            if (x < 0 .or. x > 255) call fail('the argument of '//trim(merge('ACHAR', 'CHAR ', f == CF_ACHAR))// &
                                              ', '//int_str(x)//', is not a character code from 0 to 255')
            cb(d)%s = achar(int(x))
            cdf(d) = .true.
            return
        end select
        if (f == CF_LEN) then
            ! An inquiry: the value need not be defined.
            call seti(d, int(len(cb(a)%s), kind=i8))
            return
        end if
        s = getc(a)
        back = .false.
        if (e /= 0) back = getl(e)
        select case (f)
        case (CF_LEN_TRIM); call seti(d, int(len_trim(s), kind=i8))
        case (CF_TRIM)
            cb(d)%s = trim(s)
            cdf(d) = .true.
        case (CF_ADJUSTL)
            cb(d)%s = adjustl(s)
            cdf(d) = .true.
        case (CF_ADJUSTR)
            cb(d)%s = adjustr(s)
            cdf(d) = .true.
        case (CF_INDEX)
            t = getc(b)
            call seti(d, int(index(s, t, back=back), kind=i8))
        case (CF_SPLIT)
            ! (SPLIT: slot d holds POS, and gets the next delimiter's.)
            t = getc(b)
            x = geti(d)
            if (back) then
                if (x < 1 .or. x > len(s) + 1) &
                    call fail('the POS argument of SPLIT, '//int_str(x)//', is not from 1 to '// &
                              int_str(len(s) + 1_i8)//' with BACK true')
                call seti(d, int(scan(s(1:x - 1), t, back=.true.), kind=i8))
            else
                if (x < 0 .or. x > len(s)) &
                    call fail('the POS argument of SPLIT, '//int_str(x)//', is not from 0 to '//int_str(len(s) + 0_i8))
                if (scan(s(x + 1:), t) > 0) then
                    call seti(d, x + scan(s(x + 1:), t))
                else
                    call seti(d, len(s) + 1_i8)
                end if
            end if
        case (CF_SCAN)
            t = getc(b)
            call seti(d, int(scan(s, t, back=back), kind=i8))
        case (CF_VERIFY)
            t = getc(b)
            call seti(d, int(verify(s, t, back=back), kind=i8))
        case (CF_FIT)
            ! s padded or cut to the length in slot b (of a deferred-length
            ! array, an element of which is assigned).
            cb(d)%s = fit(s, int(geti(b)))
            cdf(d) = .true.
        case (CF_REPEAT)
            x = geti(b)
            if (x < 0) call fail('the NCOPIES argument of REPEAT is negative')
            if (x*len(s) > 100000000_i8) call fail('the result of REPEAT is too long')
            cb(d)%s = repeat(s, int(x))
            cdf(d) = .true.
        case (CF_CHAR_KIND)
            ! SELECTED_CHAR_KIND(s): the kind of the character set named s
            ! (case and trailing blanks ignored), as gfortran numbers them.
            t = trim(s)
            do j = 1, len(t)
                if (t(j:j) >= 'a' .and. t(j:j) <= 'z') t(j:j) = achar(iachar(t(j:j)) - 32)
            end do
            select case (t)
            case ('DEFAULT', 'ASCII'); call seti(d, 1_i8)
            case ('ISO_10646'); call seti(d, 4_i8)
            case default; call seti(d, -1_i8)
            end select
        case (CF_IACHAR)
            if (len(s) /= 1) call fail('the argument of IACHAR must have length 1')
            call seti(d, int(iachar(s), kind=i8))
        case (CF_LGE, CF_LGT, CF_LLE, CF_LLT)
            t = getc(b)
            select case (f)
            case (CF_LGE); lb(d) = lge(s, t)
            case (CF_LGT); lb(d) = lgt(s, t)
            case (CF_LLE); lb(d) = lle(s, t)
            case default; lb(d) = llt(s, t)
            end select
            ldf(d) = .true.
        end select
    end subroutine char_function

    function getc(s) result(v)
        integer, intent(in) :: s
        character(:), allocatable :: v
        if (.not. cdf(s)) call undefined_slot(BANK_CHAR, s)
        v = cb(s)%s
    end function getc

    ! ------------------------------------------------------------ slot access
    integer(i8) function geti(s)
        integer, intent(in) :: s
        if (.not. idf(s)) call undefined_slot(BANK_INT, s)
        geti = ib(s)
    end function geti

    real(dp) function getr(s)
        integer, intent(in) :: s
        if (.not. rdf(s)) call undefined_slot(BANK_REAL, s)
        getr = rb(s)
    end function getr

    logical function getl(s)
        integer, intent(in) :: s
        if (.not. ldf(s)) call undefined_slot(BANK_LOGICAL, s)
        getl = lb(s)
    end function getl

    subroutine seti(s, v)
        integer, intent(in) :: s
        integer(i8), intent(in) :: v
        ib(s) = v
        idf(s) = .true.
    end subroutine seti

    subroutine setr(s, v, k)
        integer, intent(in) :: s, k
        real(dp), intent(in) :: v
        if (k == 4) then
            rb(s) = real(real(v, kind=sp), kind=dp)
        else
            rb(s) = v
        end if
        rdf(s) = .true.
    end subroutine setr

    subroutine setl(s, v)
        integer, intent(in) :: s
        logical, intent(in) :: v
        lb(s) = v
        ldf(s) = .true.
    end subroutine setl

    !> The REAL(16) value of COMPLEX-bank slot s (its bits).
    real(qp) function getq(s)
        integer, intent(in) :: s
        if (.not. zdf(s)) call undefined_slot(BANK_COMPLEX, s)
        getq = transfer(zb(s), 0.0_qp)
    end function getq

    subroutine setq(s, v)
        integer, intent(in) :: s
        real(qp), intent(in) :: v
        zb(s) = transfer(v, (0.0_dp, 0.0_dp))
        zdf(s) = .true.
    end subroutine setq

    !> `OP_QUAD`: REAL operation op on REAL(16) values, computed by the host
    !> in real(16), so that the results are gfortran's (see sf_bytecode for
    !> the fields).
    subroutine quad_op(op, d, a, b, c)
        integer, intent(in) :: op, d, a, b, c
        real(qp) :: u, w
        select case (op)
        case (OP_RLT); call setl(d, getq(a) < getq(b))
        case (OP_RLE); call setl(d, getq(a) <= getq(b))
        case (OP_RGT); call setl(d, getq(a) > getq(b))
        case (OP_RGE); call setl(d, getq(a) >= getq(b))
        case (OP_REQ); call setl(d, getq(a) == getq(b))
        case (OP_RNE); call setl(d, getq(a) /= getq(b))
        case (OP_RADD); call setq(d, getq(a) + getq(b))
        case (OP_RSUB); call setq(d, getq(a) - getq(b))
        case (OP_RMUL); call setq(d, getq(a)*getq(b))
        case (OP_RDIV); call setq(d, getq(a)/getq(b))
        case (OP_RPOW); call setq(d, getq(a)**getq(b))
        case (OP_RPOWI)
            if (c == 4) then
                call setq(d, getq(a)**int(geti(b), kind=i4))
            else
                call setq(d, getq(a)**geti(b))
            end if
        case (OP_RNEG); call setq(d, -getq(a))
        case (OP_RABS); call setq(d, abs(getq(a)))
        case (OP_RMIN)
            u = getq(a); w = getq(b)
            call setq(d, merge(w, u, w < u .or. ieee_is_nan(u)))
        case (OP_RMAX)
            u = getq(a); w = getq(b)
            call setq(d, merge(w, u, w > u .or. ieee_is_nan(u)))
        case (OP_RSIGN); call setq(d, sign(getq(a), getq(b)))
        case (OP_RMOD); call setq(d, mod(getq(a), getq(b)))
        case (OP_RMODULO); call setq(d, modulo(getq(a), getq(b)))
        case (OP_RATAN2); call setq(d, atan2(getq(a), getq(b)))
        case (OP_RATAN2D); call setq(d, atan2d(getq(a), getq(b)))
        case (OP_RATAN2PI); call setq(d, fold_atan2(op, getq(a), getq(b)))
        case (OP_RFUNC); call setq(d, real_func16(c, getq(a)))
        case (OP_CVT_I_R); call setq(d, real(geti(a), kind=qp))
        case (OP_CVT_R_R)
            if (c == 4) then
                call setr(d, real(real(getq(a), kind=sp), kind=dp), 4)
            else if (c == 8) then
                call setr(d, real(getq(a), kind=dp), 8)
            else
                call setq(d, real(getr(a), kind=qp))
            end if
        case (OP_CVT_R_I); call seti(d, quad_to_int(aint(getq(a)), c))
        case (OP_NINT); call seti(d, quad_to_int(anint(getq(a)), c))
        case (OP_FLOOR); call seti(d, quad_to_int(real(floor(getq(a), kind=i8), kind=qp), c))
        case (OP_CEILING); call seti(d, quad_to_int(real(ceiling(getq(a), kind=i8), kind=qp), c))
        case (OP_RMODEL)
            select case (c)
            case (MD_EXPONENT); call seti(d, int(exponent(getq(a)), kind=i8))
            case (MD_FRACTION); call setq(d, fraction(getq(a)))
            case (MD_SCALE); call setq(d, scale(getq(a), int(geti(b))))
            case (MD_SET_EXPONENT); call setq(d, set_exponent(getq(a), int(geti(b))))
            case (MD_NEAREST)
                if (getq(b) == 0) call fail('the S argument of NEAREST must not be zero')
                call setq(d, nearest(getq(a), getq(b)))
            case (MD_SPACING); call setq(d, spacing(getq(a)))
            case (MD_RRSPACING); call setq(d, rrspacing(getq(a)))
            case (MD_DIM); call setq(d, dim(getq(a), getq(b)))
            case (MD_HYPOT); call setq(d, hypot(getq(a), getq(b)))
            case default
                ! (BESSEL_JN and BESSEL_YN: a = N, b = X.)
                if (geti(a) < 0) call fail('the N argument of '//merge('BESSEL_JN', 'BESSEL_YN', c == MD_BESSEL_JN)// &
                                           ' is '//int_str(geti(a))//'; it must be at least 0')
                if (c == MD_BESSEL_JN) then
                    call setq(d, bessel_jn(int(geti(a)), getq(b)))
                else
                    call setq(d, bessel_yn(int(geti(a)), getq(b)))
                end if
            end select
        case default
            call fail('internal error: REAL(16) operation '//int_str(int(op, kind=i8)))
        end select
    end subroutine quad_op

    !> The 32 bytes of COMPLEX(16) value v, as the CHARACTER bank holds it.
    function cq_bytes(v) result(s)
        complex(qp), intent(in) :: v
        character(len=32) :: s
        s = transfer(v, s)
    end function cq_bytes

    !> The first n elements of COMPLEX(16) array a (CHARACTER elements of
    !> their bytes).
    function cq_values(a, n) result(r)
        integer, intent(in) :: a
        integer(i8), intent(in) :: n
        complex(qp) :: r(n)
        integer(i8) :: i
        do i = 1, n
            r(i) = transfer(arrs(a)%sv(i)%s, r(i))
        end do
    end function cq_values

    !> COMPLEX(16) values v into the first elements of array d.
    subroutine cq_store(d, v)
        integer, intent(in) :: d
        complex(qp), intent(in) :: v(:)
        integer(i8) :: i
        do i = 1, size(v, kind=i8)
            arrs(d)%sv(i)%s = cq_bytes(v(i))
        end do
    end subroutine cq_store

    !> The COMPLEX(16) value of CHARACTER-bank slot s (its bytes).
    complex(qp) function getcq(s)
        integer, intent(in) :: s
        if (.not. cdf(s)) call undefined_slot(BANK_CHAR, s)
        getcq = transfer(cb(s)%s, (0.0_qp, 0.0_qp))
    end function getcq

    subroutine setcq(s, v)
        integer, intent(in) :: s
        complex(qp), intent(in) :: v
        character(len=32) :: bytes
        bytes = transfer(v, bytes)
        cb(s)%s = bytes
        cdf(s) = .true.
    end subroutine setcq

    !> `OP_CQUAD`: COMPLEX operation op on COMPLEX(16) values, computed by the
    !> host in complex(16), so that the results are gfortran's (see
    !> sf_bytecode for the fields).
    subroutine cquad_op(op, d, a, b, c)
        integer, intent(in) :: op, d, a, b, c
        complex(qp) :: x, y
        real(qp) :: im
        select case (op)
        case (OP_ZADD); call setcq(d, getcq(a) + getcq(b))
        case (OP_ZSUB); call setcq(d, getcq(a) - getcq(b))
        case (OP_ZMUL); call setcq(d, getcq(a)*getcq(b))
        case (OP_ZDIV); call setcq(d, getcq(a)/getcq(b))
        case (OP_ZPOW)
            x = getcq(a); y = getcq(b)
            call setcq(d, x**y)
        case (OP_ZPOWI)
            ! c = kind of the INTEGER exponent
            if (c == 4) then
                call setcq(d, getcq(a)**int(geti(b), kind=i4))
            else
                call setcq(d, getcq(a)**geti(b))
            end if
        case (OP_ZNEG); call setcq(d, -getcq(a))
        case (OP_ZEQ); call setl(d, getcq(a) == getcq(b))
        case (OP_ZNE); call setl(d, getcq(a) /= getcq(b))
        case (OP_ZCMPLX)
            im = 0
            if (b /= 0) im = getq(b)
            call setcq(d, cmplx(getq(a), im, kind=qp))
        case (OP_ZCVT_I); call setcq(d, cmplx(real(geti(a), kind=qp), 0.0_qp, kind=qp))
        case (OP_ZCVT_Z)
            if (c == 0) then
                call setcq(d, cmplx(getz(a), kind=qp))
            else
                call setz(d, cmplx(getcq(a), kind=dp), c)
            end if
        case (OP_ZREAL); call setq(d, real(getcq(a), kind=qp))
        case (OP_ZIMAG); call setq(d, aimag(getcq(a)))
        case (OP_ZABS); call setq(d, abs(getcq(a)))
        case (OP_ZCONJG); call setcq(d, conjg(getcq(a)))
        case (OP_ZFUNC)
            x = getcq(a)
            select case (c)
            case (F_SQRT); x = sqrt(x)
            case (F_EXP); x = exp(x)
            case (F_LOG); x = log(x)
            case (F_SIN); x = sin(x)
            case (F_COS); x = cos(x)
            case (F_TAN); x = tan(x)
            case (F_ASIN); x = asin(x)
            case (F_ACOS); x = acos(x)
            case (F_ATAN); x = atan(x)
            case (F_SINH); x = sinh(x)
            case (F_COSH); x = cosh(x)
            case (F_TANH); x = tanh(x)
            case (F_ASINH); x = asinh(x)
            case (F_ACOSH); x = acosh(x)
            case (F_ATANH); x = atanh(x)
            end select
            call setcq(d, x)
        case default
            call fail('internal error: COMPLEX(16) operation '//int_str(int(op, kind=i8)))
        end select
    end subroutine cquad_op

    !> INT(x, k) of a REAL(16) whole number x, failing for NaN or out of range.
    integer(i8) function quad_to_int(x, k) result(r)
        real(qp), intent(in) :: x
        integer, intent(in) :: k
        if (ieee_is_nan(x)) call fail('REAL value NaN cannot be converted to INTEGER('//int_str(int(k, kind=i8))//')')
        if (x < real(int_min(k), kind=qp) .or. x > real(int_max(k), kind=qp)) &
            call fail('REAL value is out of the range of INTEGER('//int_str(int(k, kind=i8))//')')
        r = int(x, kind=i8)
    end function quad_to_int

    !> Elemental function f (an F_ code) of a REAL(16) value.
    recursive real(qp) function real_func16(f, x) result(r)
        integer, intent(in) :: f
        real(qp), intent(in) :: x
        select case (f)
        case (F_SQRT); r = sqrt(x)
        case (F_EXP); r = exp(x)
        case (F_LOG); r = log(x)
        case (F_LOG10); r = log10(x)
        case (F_SIN); r = sin(x)
        case (F_COS); r = cos(x)
        case (F_TAN); r = tan(x)
        case (F_ASIN); r = asin(x)
        case (F_ACOS); r = acos(x)
        case (F_ATAN); r = atan(x)
        case (F_SINH); r = sinh(x)
        case (F_COSH); r = cosh(x)
        case (F_TANH); r = tanh(x)
        case (F_AINT); r = aint(x)
        case (F_ASINH); r = asinh(x)
        case (F_ACOSH); r = acosh(x)
        case (F_ATANH); r = atanh(x)
        case (F_ERF); r = erf(x)
        case (F_ERFC); r = erfc(x)
        case (F_ERFC_SCALED); r = erfc_scaled(x)
        case (F_GAMMA); r = gamma(x)
        case (F_LOG_GAMMA); r = log_gamma(x)
        case (F_BESSEL_J0); r = bessel_j0(x)
        case (F_BESSEL_J1); r = bessel_j1(x)
        case (F_BESSEL_Y0); r = bessel_y0(x)
        case (F_BESSEL_Y1); r = bessel_y1(x)
        case (F_SIND); r = sind(x)
        case (F_COSD); r = cosd(x)
        case (F_TAND); r = tand(x)
        case (F_ASIND); r = asind(x)
        case (F_ACOSD); r = acosd(x)
        case (F_ATAND); r = atand(x)
        ! (The half-revolution functions as for constants: gfortran's library
        ! lacks them for real(16).)
        case (F_SINPI, F_COSPI, F_TANPI, F_ASINPI, F_ACOSPI, F_ATANPI)
            r = fold_trig(f, x)
        case (F_FOLD + 1:)
            ! (Of constants: as at run time, the host's real(16) functions.)
            r = real_func16(f - F_FOLD, x)
        case default; r = anint(x)
        end select
    end function real_func16

    complex(dp) function getz(s)
        integer, intent(in) :: s
        if (.not. zdf(s)) call undefined_slot(BANK_COMPLEX, s)
        getz = zb(s)
    end function getz

    subroutine setz(s, v, k)
        integer, intent(in) :: s, k
        complex(dp), intent(in) :: v
        zb(s) = zround(v, k)
        zdf(s) = .true.
    end subroutine setz

    complex(dp) function zround(v, k)
        complex(dp), intent(in) :: v
        integer, intent(in) :: k
        if (k == 4) then
            zround = cmplx(cmplx(v, kind=sp), kind=dp)
        else
            zround = v
        end if
    end function zround

    !> COMPLEX instructions. Kind 4 values are computed in single precision,
    !> as compiled code does.
    subroutine complex_op(op, d, a, b, c, k)
        !GCC$ ATTRIBUTES NOINLINE :: complex_op
        integer, intent(in) :: op, d, a, b, c, k
        complex(dp) :: x, y
        complex(sp) :: xs, ys
        real(dp) :: re, im
        integer(i8) :: n
        select case (op)
        case (OP_ZADD, OP_ZSUB, OP_ZMUL, OP_ZDIV, OP_ZPOW)
            x = getz(a); y = getz(b)
            if (k == 4) then
                xs = cmplx(x, kind=sp); ys = cmplx(y, kind=sp)
                select case (op)
                case (OP_ZADD); xs = xs + ys
                case (OP_ZSUB); xs = xs - ys
                case (OP_ZMUL); xs = xs*ys
                case (OP_ZDIV); xs = xs/ys
                case default; xs = xs**ys
                end select
                call setz(d, cmplx(xs, kind=dp), 4)
            else
                select case (op)
                case (OP_ZADD); x = x + y
                case (OP_ZSUB); x = x - y
                case (OP_ZMUL); x = x*y
                case (OP_ZDIV); x = x/y
                case default; x = x**y
                end select
                call setz(d, x, 8)
            end if
        case (OP_ZPOWI)
            ! c = kind of the INTEGER exponent
            x = getz(a); n = geti(b)
            if (k == 4) then
                xs = cmplx(x, kind=sp)
                if (c == 4) then
                    xs = xs**int(n, kind=i4)
                else
                    xs = xs**n
                end if
                call setz(d, cmplx(xs, kind=dp), 4)
            else
                if (c == 4) then
                    x = x**int(n, kind=i4)
                else
                    x = x**n
                end if
                call setz(d, x, 8)
            end if
        case (OP_ZNEG); call setz(d, -getz(a), k)
        case (OP_ZEQ); call setl(d, getz(a) == getz(b))
        case (OP_ZNE); call setl(d, getz(a) /= getz(b))
        case (OP_ZCMPLX)
            ! d = CMPLX(a, b) of kind k (b = 0: imaginary part 0)
            re = getr(a)
            im = 0
            if (b /= 0) im = getr(b)
            call setz(d, cmplx(re, im, kind=dp), k)
        case (OP_ZCVT_I)
            ! d = CMPLX(a, kind=k) of INTEGER a
            if (k == 4) then
                re = real(real(geti(a), kind=sp), kind=dp)
            else
                re = real(geti(a), kind=dp)
            end if
            call setz(d, cmplx(re, 0.0_dp, kind=dp), k)
        case (OP_ZCVT_Z); call setz(d, getz(a), k)
        case (OP_ZREAL); call setr(d, real(getz(a), kind=dp), k)
        case (OP_ZIMAG); call setr(d, aimag(getz(a)), k)
        case (OP_ZABS)
            if (k == 4) then
                call setr(d, real(abs(cmplx(getz(a), kind=sp)), kind=dp), 4)
            else
                call setr(d, abs(getz(a)), 8)
            end if
        case (OP_ZCONJG); call setz(d, conjg(getz(a)), k)
        case (OP_ZFUNC)
            ! d = f(a) of COMPLEX kind k, f the F_ code c (SQRT, EXP, LOG, SIN, ..., ASINH, ACOSH, ATANH)
            x = getz(a)
            if (k == 4) then
                xs = cmplx(x, kind=sp)
                select case (c)
                case (F_SQRT); xs = sqrt(xs)
                case (F_EXP); xs = exp(xs)
                case (F_LOG); xs = log(xs)
                case (F_SIN); xs = sin(xs)
                case (F_COS); xs = cos(xs)
                case (F_TAN); xs = tan(xs)
                case (F_ASIN); xs = asin(xs)
                case (F_ACOS); xs = acos(xs)
                case (F_ATAN); xs = atan(xs)
                case (F_SINH); xs = sinh(xs)
                case (F_COSH); xs = cosh(xs)
                case (F_TANH); xs = tanh(xs)
                case (F_ASINH); xs = asinh(xs)
                case (F_ACOSH); xs = acosh(xs)
                case (F_ATANH); xs = atanh(xs)
                end select
                call setz(d, cmplx(xs, kind=dp), 4)
            else
                select case (c)
                case (F_SQRT); x = sqrt(x)
                case (F_EXP); x = exp(x)
                case (F_LOG); x = log(x)
                case (F_SIN); x = sin(x)
                case (F_COS); x = cos(x)
                case (F_TAN); x = tan(x)
                case (F_ASIN); x = asin(x)
                case (F_ACOS); x = acos(x)
                case (F_ATAN); x = atan(x)
                case (F_SINH); x = sinh(x)
                case (F_COSH); x = cosh(x)
                case (F_TANH); x = tanh(x)
                case (F_ASINH); x = asinh(x)
                case (F_ACOSH); x = acosh(x)
                case (F_ATANH); x = atanh(x)
                end select
                call setz(d, x, 8)
            end if
        case (OP_MOVZ)
            zb(d) = getz(a)
            zdf(d) = .true.
        end select
    end subroutine complex_op

    ! ------------------------------------------------------------ errors
    ! ---------------------------------------------------------------- REPL state
    !> The kept storage is written to file path: for each entry its name, then
    !> a scalar's definition and value, or an array's allocation, bounds,
    !> values and definition; then the state of the random number generator.
    subroutine repl_save(path)
        character(*), intent(in) :: path
        integer :: u, k, id, r, nseed
        integer(i8) :: i
        integer, allocatable :: seed(:)
        ! Written in full under another name first, so that a step that fails
        ! while saving leaves no state.
        open (newunit=u, file=path//'.part', access='stream', form='unformatted', status='replace', &
              action='write')
        write (u) 'SFREPL01', size(repl_names)
        do k = 1, size(repl_names)
            write (u) len(repl_names(k)%s), repl_names(k)%s, repl_isarr(k), repl_bank(k)
            id = repl_id(k)
            if (.not. repl_isarr(k)) then
                select case (repl_bank(k))
                case (BANK_INT); write (u) idf(id), ib(id)
                case (BANK_REAL); write (u) rdf(id), rb(id)
                case (BANK_COMPLEX); write (u) zdf(id), zb(id)
                case (BANK_CHAR); write (u) cdf(id), len(cb(id)%s), cb(id)%s
                case default; write (u) ldf(id), lb(id)
                end select
                cycle
            end if
            write (u) arrs(id)%alloc .and. arrs(id)%owner
            if (.not. (arrs(id)%alloc .and. arrs(id)%owner)) cycle
            r = arrs(id)%rank
            write (u) r, arrs(id)%lo(1:r), arrs(id)%ext(1:r), arrs(id)%n, arrs(id)%ndef, arrs(id)%tracked, &
                arrs(id)%clen
            select case (arrs(id)%bank)
            case (BANK_INT); write (u) arrs(id)%iv(1:arrs(id)%n)
            case (BANK_REAL); write (u) arrs(id)%rv(1:arrs(id)%n)
            case (BANK_COMPLEX); write (u) arrs(id)%zv(1:arrs(id)%n)
            case (BANK_CHAR)
                do i = 1, arrs(id)%n
                    if (.not. allocated(arrs(id)%sv(i)%s)) arrs(id)%sv(i)%s = ''
                    write (u) len(arrs(id)%sv(i)%s), arrs(id)%sv(i)%s
                end do
            case default; write (u) arrs(id)%lv(1:arrs(id)%n)
            end select
            if (arrs(id)%ndef < arrs(id)%n) write (u) arrs(id)%def(1:arrs(id)%n)
        end do
        call random_seed(size=nseed)
        allocate (seed(nseed))
        call random_seed(get=seed)
        write (u) nseed, seed
        close (u)
        call rename(path//'.part', path, k)
    end subroutine repl_save

    !> The kept storage is restored from file path, by name: an entry whose
    !> name is gone, or whose kind changed, is dropped.
    subroutine repl_restore(path)
        character(*), intent(in) :: path
        integer :: u, ios, k, n, ln, j, id, bank, r, nseed, clen
        integer(i8) :: i, nel, ndef, lo(MAX_RANK), ext(MAX_RANK), iv
        character(8) :: magic
        character(:), allocatable :: name, sv
        logical :: isarr, def, alloc, tracked, keep, lv
        real(dp) :: rv
        complex(dp) :: zv
        integer(i8), allocatable :: ia(:)
        real(dp), allocatable :: ra(:)
        complex(dp), allocatable :: za(:)
        logical, allocatable :: la(:), da(:)
        type(string_t), allocatable :: sa(:)
        integer, allocatable :: seed(:)
        open (newunit=u, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (u) magic, n
        do k = 1, n
            read (u) ln
            allocate (character(ln) :: name)
            read (u) name, isarr, bank
            id = 0
            do j = 1, size(repl_names)
                if (repl_names(j)%s == name) then
                    if ((repl_isarr(j) .eqv. isarr) .and. repl_bank(j) == bank) id = repl_id(j)
                end if
            end do
            if (.not. isarr) then
                select case (bank)
                case (BANK_INT)
                    read (u) def, iv
                    if (id > 0) then
                        ib(id) = iv; idf(id) = def
                    end if
                case (BANK_REAL)
                    read (u) def, rv
                    if (id > 0) then
                        rb(id) = rv; rdf(id) = def
                    end if
                case (BANK_COMPLEX)
                    read (u) def, zv
                    if (id > 0) then
                        zb(id) = zv; zdf(id) = def
                    end if
                case (BANK_CHAR)
                    read (u) def, ln
                    allocate (character(ln) :: sv)
                    read (u) sv
                    if (id > 0) then
                        cb(id)%s = sv; cdf(id) = def
                    end if
                    deallocate (sv)
                case default
                    read (u) def, lv
                    if (id > 0) then
                        lb(id) = lv; ldf(id) = def
                    end if
                end select
                deallocate (name)
                cycle
            end if
            read (u) alloc
            if (.not. alloc) then
                if (id > 0) then
                    if (arrs(id)%alloc .and. .not. prog%arrays(id)%is_static) call arr_free(id)
                end if
                deallocate (name)
                cycle
            end if
            read (u) r
            read (u) lo(1:r), ext(1:r), nel, ndef, tracked, clen
            select case (bank)
            case (BANK_INT)
                allocate (ia(nel))
                read (u) ia
            case (BANK_REAL)
                allocate (ra(nel))
                read (u) ra
            case (BANK_COMPLEX)
                allocate (za(nel))
                read (u) za
            case (BANK_CHAR)
                allocate (sa(nel))
                do i = 1, nel
                    read (u) ln
                    allocate (character(ln) :: sa(i)%s)
                    read (u) sa(i)%s
                end do
            case default
                allocate (la(nel))
                read (u) la
            end select
            allocate (da(nel))
            da = .true.
            if (ndef < nel) read (u) da
            keep = id > 0
            if (keep) keep = arrs(id)%rank == r
            if (keep .and. prog%arrays(id)%is_static) keep = all(arrs(id)%ext(1:r) == ext(1:r))
            if (keep) then
                if (.not. prog%arrays(id)%is_static .or. .not. arrs(id)%alloc) &
                    call arr_allocate(id, lo(1:r), ext(1:r), tracked)
                arrs(id)%lo(1:r) = lo(1:r)
                select case (bank)
                case (BANK_INT); arrs(id)%iv(1:nel) = ia
                case (BANK_REAL); arrs(id)%rv(1:nel) = ra
                case (BANK_COMPLEX); arrs(id)%zv(1:nel) = za
                case (BANK_CHAR)
                    do i = 1, nel
                        arrs(id)%sv(i)%s = sa(i)%s
                    end do
                case default; arrs(id)%lv(1:nel) = la
                end select
                if (arrs(id)%clen < 0) arrs(id)%clen = clen
                if (ndef >= nel) then
                    if (associated(arrs(id)%def)) deallocate (arrs(id)%def)
                    arrs(id)%ndef = arrs(id)%n
                else
                    if (associated(arrs(id)%def)) deallocate (arrs(id)%def)
                    allocate (arrs(id)%def(nel))
                    arrs(id)%def = da
                    arrs(id)%ndef = ndef
                    arrs(id)%tracked = .true.
                end if
            end if
            if (allocated(ia)) deallocate (ia)
            if (allocated(ra)) deallocate (ra)
            if (allocated(za)) deallocate (za)
            if (allocated(la)) deallocate (la)
            if (allocated(sa)) deallocate (sa)
            deallocate (da, name)
        end do
        read (u, iostat=ios) nseed
        if (ios == 0) then
            allocate (seed(nseed))
            read (u, iostat=ios) seed
            if (ios == 0) call random_seed(put=seed)
        end if
        close (u)
    end subroutine repl_restore

    !> .vars: each kept variable named in names (all when names is empty) is
    !> shown, as "name = value", from the restored state.
    subroutine repl_show(shown, what)
        type(string_t), intent(in) :: shown(:)
        integer, intent(in) :: what
        integer :: k, id, r
        character(:), allocatable :: line, dims
        integer(i8) :: i
        do k = 1, size(repl_names)
            if (size(shown) > 0) then
                if (.not. any_named(repl_names(k)%s)) cycle
            else
                ! The variables of the session itself: not internal storage,
                ! nor that of modules and procedures.
                if (index(repl_names(k)%s, '$') > 0 .or. index(repl_names(k)%s, '::') > 0 .or. &
                    index(repl_names(k)%s, 'count ') == 1) cycle
            end if
            id = repl_id(k)
            if (.not. repl_isarr(k)) then
                if (what /= 0) then
                    ! Only a scalar asked for by name.
                    if (size(shown) > 0) write (output_unit, '(a)') repl_names(k)%s//': scalar'
                    cycle
                end if
                line = repl_names(k)%s//' = '//scalar_text(repl_bank(k), id, repl_kind(k))
                write (output_unit, '(a)') line
                cycle
            end if
            if (.not. arrs(id)%alloc) then
                write (output_unit, '(a)') repl_names(k)%s//': not allocated'
                cycle
            end if
            r = arrs(id)%rank
            dims = ''
            do i = 1, r
                if (i > 1) dims = dims//', '
                if (arrs(id)%lo(i) == 1) then
                    dims = dims//itoa(arrs(id)%ext(i))
                else
                    dims = dims//itoa(arrs(id)%lo(i))//':'//itoa(arrs(id)%lo(i) + arrs(id)%ext(i) - 1)
                end if
            end do
            if (what == 1) then
                write (output_unit, '(a)') repl_names(k)%s//': shape ('//dims//')'
                cycle
            else if (what == 2) then
                write (output_unit, '(a)') repl_names(k)%s//': size '//itoa(arrs(id)%n)
                cycle
            end if
            line = repl_names(k)%s//'('//dims//') ='
            do i = 1, min(arrs(id)%n, 10_i8)
                line = line//' '//element_text(id, i)
            end do
            if (arrs(id)%n > 10) line = line//' ...'
            write (output_unit, '(a)') line
        end do
    contains
        logical function any_named(nm) result(yes)
            character(*), intent(in) :: nm
            integer :: j
            yes = .false.
            ! (A structure, p, shows its components, p%x.)
            do j = 1, size(shown)
                if (shown(j)%s == nm) yes = .true.
                if (index(nm, shown(j)%s//'%') == 1) yes = .true.
            end do
        end function any_named
    end subroutine repl_show

    !> A whole number as text (for repl_show).
    function itoa(v) result(s)
        integer(i8), intent(in) :: v
        character(:), allocatable :: s
        character(24) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa

    !> For repl_show: the value in slot sl of bank bk (kind kd) as text, or
    !> "<undefined>".
    function scalar_text(bk, sl, kd) result(s)
        integer, intent(in) :: bk, sl, kd
        character(:), allocatable :: s
        character(64) :: buf
        select case (bk)
        case (BANK_INT)
            if (.not. idf(sl)) then
                s = '<undefined>'
            else
                s = itoa(ib(sl))
            end if
        case (BANK_REAL)
            if (.not. rdf(sl)) then
                s = '<undefined>'
            else
                if (kd == 4) then
                    write (buf, '(g0)') real(rb(sl), kind=kind(1.0))
                else
                    write (buf, '(g0)') rb(sl)
                end if
                s = trim(buf)
            end if
        case (BANK_COMPLEX)
            if (.not. zdf(sl)) then
                s = '<undefined>'
            else if (kd == 4) then
                write (buf, '("(",g0,",",g0,")")') real(zb(sl)%re, kind=kind(1.0)), real(zb(sl)%im, kind=kind(1.0))
                s = trim(buf)
            else
                write (buf, '("(",g0,",",g0,")")') zb(sl)%re, zb(sl)%im
                s = trim(buf)
            end if
        case (BANK_CHAR)
            if (.not. cdf(sl)) then
                s = '<undefined>'
            else
                s = '"'//cb(sl)%s//'"'
            end if
        case default
            if (.not. ldf(sl)) then
                s = '<undefined>'
            else
                s = merge('T', 'F', lb(sl))
            end if
        end select
    end function scalar_text

    function element_text(a, e) result(s)
        integer, intent(in) :: a
        integer(i8), intent(in) :: e
        character(:), allocatable :: s
        character(64) :: buf
        if (arrs(a)%ndef < arrs(a)%n) then
            if (.not. arrs(a)%def(e)) then
                s = '<undefined>'
                return
            end if
        end if
        select case (arrs(a)%bank)
        case (BANK_INT); s = itoa(arrs(a)%iv(e))
        case (BANK_REAL)
            if (arrs(a)%kind == 4) then
                write (buf, '(g0)') real(arrs(a)%rv(e), kind=kind(1.0))
            else
                write (buf, '(g0)') arrs(a)%rv(e)
            end if
            s = trim(buf)
        case (BANK_COMPLEX)
            write (buf, '("(",g0,",",g0,")")') arrs(a)%zv(e)%re, arrs(a)%zv(e)%im
            s = trim(buf)
        case (BANK_CHAR); s = '"'//arrs(a)%sv(e)%s//'"'
        case default; s = merge('T', 'F', arrs(a)%lv(e))
        end select
    end function element_text

    !> For the REPL's .module: " = value" of a scalar (slot id of bank,
    !> kind), or "(shape) = values" of an array (array id; its first ten
    !> elements), as .vars shows them.
    function repl_value_text(isarr, bank, id, kind) result(s)
        logical, intent(in) :: isarr
        integer, intent(in) :: bank, id, kind
        character(:), allocatable :: s
        integer(i8) :: i
        if (.not. isarr) then
            s = ' = '//scalar_text(bank, id, kind)
            return
        end if
        if (.not. arrs(id)%alloc) then
            s = ': not allocated'
            return
        end if
        s = '('
        do i = 1, arrs(id)%rank
            if (i > 1) s = s//', '
            if (arrs(id)%lo(i) == 1) then
                s = s//itoa(arrs(id)%ext(i))
            else
                s = s//itoa(arrs(id)%lo(i))//':'//itoa(arrs(id)%lo(i) + arrs(id)%ext(i) - 1)
            end if
        end do
        s = s//') ='
        do i = 1, min(arrs(id)%n, 10_i8)
            s = s//' '//element_text(id, i)
        end do
        if (arrs(id)%n > 10) s = s//' ...'
    end function repl_value_text

    !> A format used with a comma missing between two items, (F5.1 F5.1):
    !> gfortran's run-time error, though it compiles the format.
    subroutine check_commas(fm)
        type(format_t), intent(in) :: fm
        if (fm%no_comma == 0) return
        call fail('Missing comma between descriptors in the format "'//fm%source//'", before "'// &
                  fm%source(fm%no_comma:min(fm%no_comma + 5, len(fm%source)))//'"')
    end subroutine check_commas

    subroutine fail(msg)
        character(*), intent(in) :: msg
        if (constant_mode) then
            call die(prog%line(pc), prog%col(pc), 'in a constant expression: '//msg, EXIT_SOURCE_ERROR)
        end if
        call die(prog%line(pc), prog%col(pc), msg, EXIT_RUNTIME_ERROR)
    end subroutine fail

    !> Kept out of line so that the slot accessors stay small enough to inline.
    subroutine undefined_slot(bank, s)
        !GCC$ ATTRIBUTES NOINLINE :: undefined_slot
        integer, intent(in) :: bank, s
        call check_absent(bank, s)
        select case (bank)
        case (BANK_INT); call undefined(prog%iname(s)%s)
        case (BANK_REAL); call undefined(prog%rname(s)%s)
        case (BANK_COMPLEX); call undefined(prog%zname(s)%s)
        case (BANK_CHAR); call undefined(prog%cname(s)%s)
        case default; call undefined(prog%lname(s)%s)
        end select
    end subroutine undefined_slot

    !> Report use of an absent OPTIONAL argument as such.
    subroutine check_absent(bank, s)
        integer, intent(in) :: bank, s
        integer :: i
        do i = 1, prog%nopt
            if (prog%opt_bank(i) == bank .and. prog%opt_store(i) == s) then
                if (.not. ldf(prog%opt_pres(i))) cycle
                if (lb(prog%opt_pres(i))) cycle
                if (bank == 0) then
                    call fail('OPTIONAL argument "'//aname(s)//'" is not present')
                else
                    select case (bank)
                    case (BANK_INT); call fail('OPTIONAL argument "'//prog%iname(s)%s//'" is not present')
                    case (BANK_REAL); call fail('OPTIONAL argument "'//prog%rname(s)%s//'" is not present')
                    case (BANK_COMPLEX); call fail('OPTIONAL argument "'//prog%zname(s)%s//'" is not present')
                    case (BANK_CHAR); call fail('OPTIONAL argument "'//prog%cname(s)%s//'" is not present')
                    case default; call fail('OPTIONAL argument "'//prog%lname(s)%s//'" is not present')
                    end select
                end if
            end if
        end do
    end subroutine check_absent

    subroutine undefined(name)
        character(*), intent(in) :: name
        if (len(name) > 0) then
            call fail('variable "'//name//'" is used before it is defined')
        else
            call fail('internal error: undefined temporary')
        end if
    end subroutine undefined

    subroutine overflow()
        call fail('INTEGER overflow')
    end subroutine overflow

    !> --complex-as-real (see OP_ZASREAL): the elements of COMPLEX array and
    !> REAL array, two REALs for each COMPLEX, in array element order. A
    !> new array is a rank-1 temporary; an element is defined when its
    !> parts are.
    subroutine complex_as_real(d, a, k)
        integer, intent(in) :: d, a, k
        integer(i8) :: j, n
        logical :: tracked
        if (.not. arrs(a)%alloc) call fail('array "'//aname(a)//'" is not allocated')
        tracked = associated(arrs(a)%def)
        select case (k)
        case (1)
            n = arrs(a)%n
            call arr_allocate(d, [1_i8], [2*n], .false.)
            arrs(d)%tracked = .true.
            do j = 1, n
                arrs(d)%rv(2*j - 1) = real(arrs(a)%zv(j), kind=dp)
                arrs(d)%rv(2*j) = aimag(arrs(a)%zv(j))
            end do
            if (tracked) then
                do j = 1, n
                    if (.not. arrs(a)%def(j)) then
                        call mark_undefined(d, 2*j - 1)
                        call mark_undefined(d, 2*j)
                    end if
                end do
            end if
        case (3)
            n = arrs(a)%n
            if (mod(n, 2_i8) /= 0) call fail('REAL array "'//aname(a)//'" passed as a COMPLEX array has an '// &
                                             'odd number of elements, '//int_str(n))
            call arr_allocate(d, [1_i8], [n/2], .false.)
            arrs(d)%tracked = .true.
            do j = 1, n/2
                arrs(d)%zv(j) = cmplx(arrs(a)%rv(2*j - 1), arrs(a)%rv(2*j), kind=dp)
            end do
            if (tracked) then
                do j = 1, n/2
                    if (.not. (arrs(a)%def(2*j - 1) .and. arrs(a)%def(2*j))) call mark_undefined(d, j)
                end do
            end if
        case (2)
            ! REAL temporary a back into COMPLEX array d.
            n = min(arrs(d)%n, arrs(a)%n/2)
            do j = 1, n
                arrs(d)%zv(j) = cmplx(arrs(a)%rv(2*j - 1), arrs(a)%rv(2*j), kind=dp)
                if (tracked) then
                    if (arrs(a)%def(2*j - 1) .and. arrs(a)%def(2*j)) then
                        if (associated(arrs(d)%def)) call mark_defined(d, j)
                    else
                        call mark_undefined(d, j)
                    end if
                else if (associated(arrs(d)%def)) then
                    call mark_defined(d, j)
                end if
            end do
        case (4)
            ! COMPLEX temporary a back into REAL array d.
            n = min(arrs(d)%n/2, arrs(a)%n)
            do j = 1, n
                arrs(d)%rv(2*j - 1) = real(arrs(a)%zv(j), kind=dp)
                arrs(d)%rv(2*j) = aimag(arrs(a)%zv(j))
                if (tracked) then
                    if (.not. arrs(a)%def(j)) then
                        call mark_undefined(d, 2*j - 1)
                        call mark_undefined(d, 2*j)
                        cycle
                    end if
                end if
                if (associated(arrs(d)%def)) then
                    call mark_defined(d, 2*j - 1)
                    call mark_defined(d, 2*j)
                end if
            end do
        end select
    end subroutine complex_as_real

    !> The value r, outside the range of INTEGER(k): an error, or with
    !> -fwrapv, r wrapped around to that range (two's complement), as
    !> gfortran -fwrapv computes it.
    integer(i8) function wrapped(r, k) result(w)
        integer(i16), intent(in) :: r
        integer, intent(in) :: k
        integer(i16) :: m, v
        if (.not. wrap_ints) call overflow()
        m = shiftl(1_i16, 8*k)
        v = modulo(r, m)
        if (v >= m/2) v = v - m
        w = int(v, kind=i8)
    end function wrapped

    !> The largest value of INTEGER kind k (1, 2, 4 or 8).
    pure integer(i8) function int_max(k)
        integer, intent(in) :: k
        int_max = maskr(8*k - 1, kind=i8)
    end function int_max

    !> The smallest value of INTEGER kind k (1, 2, 4 or 8).
    pure integer(i8) function int_min(k)
        integer, intent(in) :: k
        int_min = -int_max(k) - 1
    end function int_min

    !> The low 8*k bits of v as an INTEGER(k) value (two's complement).
    pure integer(i8) function sign_extended(v, k) result(w)
        integer(i8), intent(in) :: v
        integer, intent(in) :: k
        if (k >= 8) then
            w = v
            return
        end if
        w = iand(v, maskr(8*k, kind=i8))
        if (btest(w, 8*k - 1)) w = w - shiftl(1_i8, 8*k)
    end function sign_extended

    ! ------------------------------------------------------------ INTEGER helpers
    logical function add_overflows(x, y, k)
        integer(i8), intent(in) :: x, y
        integer, intent(in) :: k
        if (k < 8) then
            add_overflows = x + y > int_max(k) .or. x + y < int_min(k)
        else
            add_overflows = (y > 0 .and. x > MAX8 - y) .or. (y < 0 .and. x < MIN8 - y)
        end if
    end function add_overflows

    integer(i8) function negate(x, k)
        integer(i8), intent(in) :: x
        integer, intent(in) :: k
        if (x == int_min(k)) then
            negate = wrapped(-int(x, kind=i16), k)
            return
        end if
        negate = -x
    end function negate

    !> x*y of INTEGER kind k, with overflow an error (or wrapped, with -fwrapv).
    integer(i8) function checked_mul(x, y, k) result(r)
        integer(i8), intent(in) :: x, y
        integer, intent(in) :: k
        logical :: over
        if (k < 8) then
            r = x*y      ! cannot overflow int64 for INTEGER(4) or smaller operands
            if (r > int_max(k) .or. r < int_min(k)) r = wrapped(int(r, kind=i16), k)
            return
        end if
        if (x == 0 .or. y == 0) then
            r = 0
            return
        end if
        if (x > 0) then
            if (y > 0) then
                over = x > MAX8/y
            else
                over = y < MIN8/x
            end if
        else
            if (y > 0) then
                over = x < MIN8/y
            else
                over = x < MAX8/y
            end if
        end if
        if (over) then
            r = wrapped(int(x, kind=i16)*y, 8)
        else
            r = x*y
        end if
    end function checked_mul

    !> Fortran INTEGER exponentiation: a negative power gives 1/(x**-n) truncated.
    integer(i8) function int_power(x, n, k) result(r)
        integer(i8), intent(in) :: x, n
        integer, intent(in) :: k
        integer(i8) :: base, e
        if (n < 0) then
            if (x == 0) call fail('zero raised to a negative power')
            if (x == 1) then
                r = 1
            else if (x == -1) then
                r = merge(1_i8, -1_i8, mod(n, 2_i8) == 0)
            else
                r = 0
            end if
            return
        end if
        r = 1
        base = x
        e = n
        do while (e > 0)
            if (iand(e, 1_i8) == 1) r = checked_mul(r, base, k)
            e = shiftr(e, 1)
            if (e > 0) base = checked_mul(base, base, k)
        end do
    end function int_power

    integer(i8) function trip_count(start, finish, step) result(n)
        integer(i8), intent(in) :: start, finish, step
        if (step == 0) call fail('DO loop step is zero')
        if (step > 0) then
            if (finish < start) then
                n = 0
                return
            end if
            if (start < 0 .and. finish > MAX8 + start) call fail('DO loop iteration count is too large')
            n = (finish - start)/step + 1
        else
            if (finish > start) then
                n = 0
                return
            end if
            if (start > 0 .and. finish < MIN8 + start) call fail('DO loop iteration count is too large')
            n = (start - finish)/(-step) + 1
        end if
    end function trip_count

    !> Convert an integral REAL value to INTEGER(k), diagnosing NaN and range.
    integer(i8) function real_to_int(v, k) result(r)
        real(dp), intent(in) :: v
        integer, intent(in) :: k
        real(dp) :: lo, hi
        lo = -2.0_dp**(8*k - 1); hi = 2.0_dp**(8*k - 1)
        if (ieee_is_nan(v) .or. v < lo .or. v >= hi) &
            call fail('REAL value is out of range for INTEGER('//int_str(int(k, kind=i8))//')')
        r = int(v, kind=i8)
    end function real_to_int

    ! ------------------------------------------------------------ REAL helpers
    real(sp) function real_binary4(op, x, y, c) result(r)
        integer, intent(in) :: op, c
        real(sp), intent(in) :: x, y
        if (c == 1 .and. (op == OP_RATAN2D .or. op == OP_RATAN2PI)) then
            r = real(fold_atan2(op, real(x, kind=qp), real(y, kind=qp)), kind=sp)
            return
        end if
        select case (op)
        case (OP_RMOD); r = mod(x, y)
        case (OP_RMODULO); r = modulo(x, y)
        case (OP_RATAN2D); r = atan2d(x, y)
        case (OP_RATAN2PI); r = sf_atan2pi(x, y)
        case default; r = atan2(x, y)
        end select
    end function real_binary4

    real(dp) function real_binary8(op, x, y, c) result(r)
        integer, intent(in) :: op, c
        real(dp), intent(in) :: x, y
        if (c == 1 .and. (op == OP_RATAN2D .or. op == OP_RATAN2PI)) then
            r = real(fold_atan2(op, real(x, kind=qp), real(y, kind=qp)), kind=dp)
            return
        end if
        select case (op)
        case (OP_RMOD); r = mod(x, y)
        case (OP_RMODULO); r = modulo(x, y)
        case (OP_RATAN2D); r = atan2d(x, y)
        case (OP_RATAN2PI); r = sf_atan2pi(x, y)
        case default; r = atan2(x, y)
        end select
    end function real_binary8

    !> The degree and half-revolution functions (and the elementary ones) of
    !> constant arguments, correctly rounded as gfortran folds them (with
    !> MPFR): by real(16)
    !> arithmetic, exact at multiples of a quarter turn.
    real(qp) function fold_trig(f, x) result(r)
        integer, intent(in) :: f
        real(qp), intent(in) :: x
        real(qp), parameter :: pi_q = acos(-1.0_qp)
        real(qp) :: t, per, h
        integer :: which
        select case (f)
        case (F_SIND, F_COSD, F_TAND, F_SINPI, F_COSPI, F_TANPI)
            per = merge(360.0_qp, 2.0_qp, f <= F_TAND)
            which = modulo(f - F_SIND, 6)          ! 0 sin, 1 cos, 2 tan
            t = modulo(x, per)
            h = per/4
            if (modulo(t, h) == 0) then
                select case (nint(t/h))
                case (0)
                    r = merge(1.0_qp, sign(0.0_qp, x), which == 1)
                case (1)
                    select case (which)
                    case (0); r = 1
                    case (1); r = 0
                    case default; r = ieee_value(r, ieee_positive_inf)
                    end select
                case (2)
                    select case (which)
                    case (0); r = sign(0.0_qp, x)
                    case (1); r = -1
                    case default; r = -sign(0.0_qp, x)
                    end select
                case default
                    select case (which)
                    case (0); r = -1
                    case (1); r = 0
                    case default; r = ieee_value(r, ieee_negative_inf)
                    end select
                end select
                return
            end if
            t = t*(2*pi_q/per)
            select case (which)
            case (0); r = sin(t)
            case (1); r = cos(t)
            case default; r = tan(t)
            end select
        case (F_ASIND); r = asin(x)*(180/pi_q)
        case (F_ACOSD); r = acos(x)*(180/pi_q)
        case (F_ATAND); r = atan(x)*(180/pi_q)
        case (F_ASINPI); r = asin(x)/pi_q
        case (F_ACOSPI); r = acos(x)/pi_q
        case (F_ATANPI); r = atan(x)/pi_q
        ! (And the elementary functions, which gfortran folds correctly
        ! rounded too, where the C libraries are not always: tan(1.0d0) on
        ! macOS.)
        case (F_EXP); r = exp(x)
        case (F_LOG); r = log(x)
        case (F_LOG10); r = log10(x)
        case (F_SIN); r = sin(x)
        case (F_COS); r = cos(x)
        case (F_TAN); r = tan(x)
        case (F_ASIN); r = asin(x)
        case (F_ACOS); r = acos(x)
        case (F_ATAN); r = atan(x)
        case (F_SINH); r = sinh(x)
        case (F_COSH); r = cosh(x)
        case (F_TANH); r = tanh(x)
        case (F_ASINH); r = asinh(x)
        case (F_ACOSH); r = acosh(x)
        case (F_ATANH); r = atanh(x)
        case (F_ERF); r = erf(x)
        case default; r = erfc(x)
        end select
    end function fold_trig

    real(qp) function fold_atan2(op, y, x) result(r)
        integer, intent(in) :: op
        real(qp), intent(in) :: y, x
        real(qp), parameter :: pi_q = acos(-1.0_qp)
        if (op == OP_RATAN2D) then
            r = atan2(y, x)*(180/pi_q)
        else
            r = atan2(y, x)/pi_q
        end if
    end function fold_atan2

    !> Elemental function f (an F_ code) of a REAL(4) value, computed in single
    !> precision as compiled code computes it.
    real(sp) function real_func4(f, x) result(r)
        integer, intent(in) :: f
        real(sp), intent(in) :: x
        select case (f)
        case (F_SQRT); r = sqrt(x)
        case (F_EXP); r = exp(x)
        case (F_LOG); r = log(x)
        case (F_LOG10); r = log10(x)
        case (F_SIN); r = sin(x)
        case (F_COS); r = cos(x)
        case (F_TAN); r = tan(x)
        case (F_ASIN); r = asin(x)
        case (F_ACOS); r = acos(x)
        case (F_ATAN); r = atan(x)
        case (F_SINH); r = sinh(x)
        case (F_COSH); r = cosh(x)
        case (F_TANH); r = tanh(x)
        case (F_AINT); r = aint(x)
        case (F_ASINH); r = asinh(x)
        case (F_ACOSH); r = acosh(x)
        case (F_ATANH); r = atanh(x)
        case (F_ERF); r = erf(x)
        case (F_ERFC); r = erfc(x)
        case (F_ERFC_SCALED); r = erfc_scaled(x)
        ! (GAMMA in double, rounded once: glibc before 2.39 is several ulps off,
        ! gamma(4.0) = 6.00000048, where gfortran folds a constant exactly.)
        case (F_GAMMA); r = real(gamma(real(x, kind=dp)), kind=sp)
        case (F_LOG_GAMMA); r = log_gamma(x)
        case (F_BESSEL_J0); r = bessel_j0(x)
        case (F_BESSEL_J1); r = bessel_j1(x)
        case (F_BESSEL_Y0); r = bessel_y0(x)
        case (F_BESSEL_Y1); r = bessel_y1(x)
        ! (The degree functions correctly rounded, as the half-revolution
        ! ones, in sf_pi_math: the C libraries' are not always, tand(30.0) is
        ! 0.577350318 with gfortran on Linux.)
        case (F_SIND); r = sf_sind(x)
        case (F_COSD); r = sf_cosd(x)
        case (F_TAND); r = sf_tand(x)
        case (F_ASIND); r = sf_asind(x)
        case (F_ACOSD); r = sf_acosd(x)
        case (F_ATAND); r = sf_atand(x)
        case (F_SINPI); r = sf_sinpi(x)
        case (F_COSPI); r = sf_cospi(x)
        case (F_TANPI); r = sf_tanpi(x)
        case (F_ASINPI); r = sf_asinpi(x)
        case (F_ACOSPI); r = sf_acospi(x)
        case (F_ATANPI); r = sf_atanpi(x)
        case (F_FOLD + 1:); r = real(fold_trig(f - F_FOLD, real(x, kind=qp)), kind=sp)
        case default; r = anint(x)
        end select
    end function real_func4

    !> Elemental function f (an F_ code) of a REAL(8) value.
    real(dp) function real_func8(f, x) result(r)
        integer, intent(in) :: f
        real(dp), intent(in) :: x
        select case (f)
        case (F_SQRT); r = sqrt(x)
        case (F_EXP); r = exp(x)
        case (F_LOG); r = log(x)
        case (F_LOG10); r = log10(x)
        case (F_SIN); r = sin(x)
        case (F_COS); r = cos(x)
        case (F_TAN); r = tan(x)
        case (F_ASIN); r = asin(x)
        case (F_ACOS); r = acos(x)
        case (F_ATAN); r = atan(x)
        case (F_SINH); r = sinh(x)
        case (F_COSH); r = cosh(x)
        case (F_TANH); r = tanh(x)
        case (F_AINT); r = aint(x)
        case (F_ASINH); r = asinh(x)
        case (F_ACOSH); r = acosh(x)
        case (F_ATANH); r = atanh(x)
        case (F_ERF); r = erf(x)
        case (F_ERFC); r = erfc(x)
        case (F_ERFC_SCALED); r = erfc_scaled(x)
        case (F_GAMMA); r = gamma(x)
        case (F_LOG_GAMMA); r = log_gamma(x)
        case (F_BESSEL_J0); r = bessel_j0(x)
        case (F_BESSEL_J1); r = bessel_j1(x)
        case (F_BESSEL_Y0); r = bessel_y0(x)
        case (F_BESSEL_Y1); r = bessel_y1(x)
        case (F_SIND); r = sf_sind(x)
        case (F_COSD); r = sf_cosd(x)
        case (F_TAND); r = sf_tand(x)
        case (F_ASIND); r = sf_asind(x)
        case (F_ACOSD); r = sf_acosd(x)
        case (F_ATAND); r = sf_atand(x)
        case (F_SINPI); r = sf_sinpi(x)
        case (F_COSPI); r = sf_cospi(x)
        case (F_TANPI); r = sf_tanpi(x)
        case (F_ASINPI); r = sf_asinpi(x)
        case (F_ACOSPI); r = sf_acospi(x)
        case (F_ATANPI); r = sf_atanpi(x)
        case (F_FOLD + 1:); r = real(fold_trig(f - F_FOLD, real(x, kind=qp)), kind=dp)
        case default; r = anint(x)
        end select
    end function real_func8

    !> OP_IBIT with an INTEGER result: the bit intrinsics on INTEGER(k) x and
    !> y, computed in the kind's own width. Arguments out of range, which the
    !> standard does not allow and compiled code does not check, are errors.
    integer(i8) function bit_op(sel, x, y, k) result(r)
        integer, intent(in) :: sel, k
        integer(i8), intent(in) :: x, y
        integer(i4) :: x4, y4
        integer :: nb, n
        nb = 8*k
        select case (sel)
        case (BI_ISHFT)
            if (abs(y) > nb) call fail('the SHIFT argument of ISHFT is '//int_str(y)//', outside -'// &
                                       int_str(int(nb, kind=i8))//' to '//int_str(int(nb, kind=i8)))
        case (BI_SHIFTL, BI_SHIFTR, BI_SHIFTA)
            if (y < 0 .or. y > nb) call fail('the SHIFT argument of '//trim(shift_name(sel))//' is '// &
                                              int_str(y)//', outside 0 to '//int_str(int(nb, kind=i8)))
        case (BI_IBSET, BI_IBCLR)
            if (y < 0 .or. y >= nb) call fail('the POS argument of '//merge('IBSET', 'IBCLR', sel == BI_IBSET)// &
                                               ' is '//int_str(y)//', outside 0 to '//int_str(int(nb - 1, kind=i8)))
        case (BI_MASKL, BI_MASKR)
            if (x < 0 .or. x > nb) call fail('the I argument of '//merge('MASKL', 'MASKR', sel == BI_MASKL)// &
                                              ' is '//int_str(x)//', outside 0 to '//int_str(int(nb, kind=i8)))
        case (BI_IDIM)
            r = 0
            if (x > y) then
                if (k < 8) then
                    r = x - y
                    if (r > int_max(k)) r = wrapped(int(r, kind=i16), k)
                else
                    if (y < 0 .and. x > huge(x) + y) then
                        r = wrapped(int(x, kind=i16) - y, 8)
                    else
                        r = x - y
                    end if
                end if
            end if
            return
        end select
        n = int(y)
        if (k < 4) then
            r = small_bit_op(sel, x, y, n, k)
        else if (k == 4) then
            x4 = int(x, kind=i4)
            y4 = 0
            if (sel <= BI_IEOR) y4 = int(y, kind=i4)
            select case (sel)
            case (BI_IAND); r = iand(x4, y4)
            case (BI_IOR); r = ior(x4, y4)
            case (BI_IEOR); r = ieor(x4, y4)
            case (BI_ISHFT); r = ishft(x4, n)
            case (BI_IBSET); r = ibset(x4, n)
            case (BI_IBCLR); r = ibclr(x4, n)
            case (BI_NOT); r = not(x4)
            case (BI_POPCNT); r = popcnt(x4)
            case (BI_POPPAR); r = poppar(x4)
            case (BI_LEADZ); r = leadz(x4)
            case (BI_TRAILZ); r = trailz(x4)
            case (BI_SHIFTL); r = shiftl(x4, n)
            case (BI_SHIFTR); r = shiftr(x4, n)
            case (BI_SHIFTA); r = shifta(x4, n)
            case (BI_MASKL); r = maskl(int(x), kind=i4)
            case default; r = maskr(int(x), kind=i4)
            end select
        else
            select case (sel)
            case (BI_IAND); r = iand(x, y)
            case (BI_IOR); r = ior(x, y)
            case (BI_IEOR); r = ieor(x, y)
            case (BI_ISHFT); r = ishft(x, n)
            case (BI_IBSET); r = ibset(x, n)
            case (BI_IBCLR); r = ibclr(x, n)
            case (BI_NOT); r = not(x)
            case (BI_POPCNT); r = popcnt(x)
            case (BI_POPPAR); r = poppar(x)
            case (BI_LEADZ); r = leadz(x)
            case (BI_TRAILZ); r = trailz(x)
            case (BI_SHIFTL); r = shiftl(x, n)
            case (BI_SHIFTR); r = shiftr(x, n)
            case (BI_SHIFTA); r = shifta(x, n)
            case (BI_MASKL); r = maskl(int(x), kind=i8)
            case default; r = maskr(int(x), kind=i8)
            end select
        end if
    contains
        !> The result of bit function sel for INTEGER kind 1 or 2: the
        !> operation on the value's nb bits, sign-extended back.
        integer(i8) function small_bit_op(sel, x, y, n, k) result(r)
            integer, intent(in) :: sel, n, k
            integer(i8), intent(in) :: x, y
            integer(i8) :: u
            integer :: nb
            nb = 8*k
            u = iand(x, maskr(nb, kind=i8))
            select case (sel)
            case (BI_IAND); r = iand(x, y)
            case (BI_IOR); r = ior(x, y)
            case (BI_IEOR); r = ieor(x, y)
            case (BI_ISHFT); r = ishft(u, n)
            case (BI_IBSET); r = ibset(x, n)
            case (BI_IBCLR); r = ibclr(x, n)
            case (BI_NOT); r = not(x)
            case (BI_POPCNT); r = popcnt(u)
            case (BI_POPPAR); r = poppar(u)
            case (BI_LEADZ); r = leadz(u) - (64 - nb)
            case (BI_TRAILZ); r = min(trailz(u), nb)
            case (BI_SHIFTL); r = shiftl(u, n)
            case (BI_SHIFTR); r = shiftr(u, n)
            case (BI_SHIFTA); r = shifta(x, min(n, 63))
            case (BI_MASKL); r = shiftl(maskr(int(x), kind=i8), nb - int(x))
            case default; r = maskr(int(x), kind=i8)
            end select
            if (sel /= BI_POPCNT .and. sel /= BI_POPPAR .and. sel /= BI_LEADZ .and. sel /= BI_TRAILZ) &
                r = sign_extended(r, k)
        end function small_bit_op
        function shift_name(s) result(t)
            integer, intent(in) :: s
            character(6) :: t
            select case (s)
            case (BI_SHIFTL); t = 'SHIFTL'
            case (BI_SHIFTR); t = 'SHIFTR'
            case default; t = 'SHIFTA'
            end select
        end function shift_name
    end function bit_op

    !> OP_IBIT with a LOGICAL result: BTEST, and the unsigned comparisons.
    logical function bit_test(sel, x, y, k) result(r)
        integer, intent(in) :: sel, k
        integer(i8), intent(in) :: x, y
        if (sel == BI_BTEST) then
            if (y < 0 .or. y >= 8*k) call fail('the POS argument of BTEST is '//int_str(y)//', outside 0 to '// &
                                               int_str(int(8*k - 1, kind=i8)))
            r = btest(x, int(y))
            return
        end if
        if (k < 4) then
            select case (sel)
            case (BI_BGE); r = iand(x, maskr(8*k, kind=i8)) >= iand(y, maskr(8*k, kind=i8))
            case (BI_BGT); r = iand(x, maskr(8*k, kind=i8)) > iand(y, maskr(8*k, kind=i8))
            case (BI_BLE); r = iand(x, maskr(8*k, kind=i8)) <= iand(y, maskr(8*k, kind=i8))
            case default; r = iand(x, maskr(8*k, kind=i8)) < iand(y, maskr(8*k, kind=i8))
            end select
        else if (k == 4) then
            select case (sel)
            case (BI_BGE); r = bge(int(x, kind=i4), int(y, kind=i4))
            case (BI_BGT); r = bgt(int(x, kind=i4), int(y, kind=i4))
            case (BI_BLE); r = ble(int(x, kind=i4), int(y, kind=i4))
            case default; r = blt(int(x, kind=i4), int(y, kind=i4))
            end select
        else
            select case (sel)
            case (BI_BGE); r = bge(x, y)
            case (BI_BGT); r = bgt(x, y)
            case (BI_BLE); r = ble(x, y)
            case default; r = blt(x, y)
            end select
        end if
    end function bit_test

    !> IBITS(x, pos, len) of INTEGER(kind) x; kind + 100 or + 200 when MVBITS
    !> uses it for its FROMPOS or TOPOS.
    integer(i8) function bits_of(x, pos, len, kind) result(r)
        integer(i8), intent(in) :: x, pos, len
        integer, intent(in) :: kind
        integer :: k
        character(:), allocatable :: what
        k = mod(kind, 100)
        select case (kind/100)
        case (0); what = 'the POS and LEN arguments of IBITS'
        case (1); what = 'the FROMPOS and LEN arguments of MVBITS'
        case default; what = 'the TOPOS and LEN arguments of MVBITS'
        end select
        if (pos < 0 .or. len < 0 .or. pos + len > 8*k) &
            call fail(what//' are '//int_str(pos)//' and '//int_str(len)// &
                      '; they must be at least 0, with their sum at most '//int_str(int(8*k, kind=i8)))
        if (k < 4) then
            r = sign_extended(ibits(x, int(pos), int(len)), k)
        else if (k == 4) then
            r = ibits(int(x, kind=i4), int(pos), int(len))
        else
            r = ibits(x, int(pos), int(len))
        end if
    end function bits_of

    !> ISHFTC(x, shift, size) of INTEGER(k) x.
    integer(i8) function circular_shift(x, shift, size, k) result(r)
        integer(i8), intent(in) :: x, shift, size
        integer, intent(in) :: k
        if (size < 1 .or. size > 8*k) call fail('the SIZE argument of ISHFTC is '//int_str(size)// &
                                                ', outside 1 to '//int_str(int(8*k, kind=i8)))
        if (abs(shift) > size) call fail('the SHIFT argument of ISHFTC is '//int_str(shift)// &
                                         ', larger in magnitude than SIZE, '//int_str(size))
        if (k < 4) then
            r = sign_extended(ishftc(iand(x, maskr(8*k, kind=i8)), int(shift), int(size)), k)
        else if (k == 4) then
            r = ishftc(int(x, kind=i4), int(shift), int(size))
        else
            r = ishftc(x, int(shift), int(size))
        end if
    end function circular_shift

    !> EXPONENT of REAL(k) x.
    integer(i8) function model_exponent(x, k) result(r)
        real(dp), intent(in) :: x
        integer, intent(in) :: k
        if (k == 4) then
            r = exponent(real(x, kind=sp))
        else
            r = exponent(x)
        end if
    end function model_exponent

    !> OP_RMODEL with a REAL result (see the MD_ selectors): x and y are REAL
    !> arguments, i an INTEGER one; computed in kind k.
    real(dp) function model_op(sel, x, y, i, k) result(r)
        integer, intent(in) :: sel, k
        real(dp), intent(in) :: x, y
        integer(i8), intent(in) :: i
        real(sp) :: x4, y4
        if (sel == MD_NEAREST .and. y == 0) call fail('the S argument of NEAREST must not be zero')
        if ((sel == MD_BESSEL_JN .or. sel == MD_BESSEL_YN) .and. i < 0) &
            call fail('the N argument of '//merge('BESSEL_JN', 'BESSEL_YN', sel == MD_BESSEL_JN)// &
                      ' is '//int_str(i)//'; it must be at least 0')
        if (k == 4) then
            x4 = real(x, kind=sp)
            y4 = real(y, kind=sp)
            select case (sel)
            case (MD_FRACTION); r = fraction(x4)
            case (MD_SCALE); r = scale(x4, int(i))
            case (MD_SET_EXPONENT); r = set_exponent(x4, int(i))
            case (MD_NEAREST); r = nearest(x4, y4)
            case (MD_SPACING); r = spacing(x4)
            case (MD_RRSPACING); r = rrspacing(x4)
            case (MD_DIM); r = dim(x4, y4)
            case (MD_HYPOT); r = hypot(x4, y4)
            case (MD_BESSEL_JN); r = bessel_jn(int(i), x4)
            case default; r = bessel_yn(int(i), x4)
            end select
        else
            select case (sel)
            case (MD_FRACTION); r = fraction(x)
            case (MD_SCALE); r = scale(x, int(i))
            case (MD_SET_EXPONENT); r = set_exponent(x, int(i))
            case (MD_NEAREST); r = nearest(x, y)
            case (MD_SPACING); r = spacing(x)
            case (MD_RRSPACING); r = rrspacing(x)
            case (MD_DIM); r = dim(x, y)
            case (MD_HYPOT); r = hypot(x, y)
            case (MD_BESSEL_JN); r = bessel_jn(int(i), x)
            case default; r = bessel_yn(int(i), x)
            end select
        end if
    end function model_op

    ! ------------------------------------------------------------ native procedures
    !> The body of native procedure idx (0: one that cannot be called, with
    !> message msg): pass the addresses of its arguments' storage, and of its
    !> result, to its wrapper. Arguments of INTENT(IN) must be defined;
    !> afterwards the others are.
    subroutine native_op(idx, msg)
        !GCC$ ATTRIBUTES NOINLINE :: native_op
        integer, intent(in) :: idx, msg
        type(c_ptr), allocatable :: argv(:)
        integer(c_int64_t) :: dims(64)
        integer :: i, j, nd, s, r
        logical :: absent
        if (idx == 0) call fail(prog%strings(msg)%s)
        associate (nt => prog%natives(idx))
            allocate (argv(size(nt%args)))
            nd = 0
            do i = 1, size(nt%args)
                s = nt%args(i)%store
                r = nt%args(i)%rank
                absent = .false.
                if (nt%args(i)%pres /= 0) absent = .not. lb(nt%args(i)%pres)
                if (absent) then
                    argv(i) = c_null_ptr
                    dims(nd + 1:nd + r) = 0
                    nd = nd + r
                    cycle
                end if
                if (r == 0) then
                    if (nt%args(i)%intent == 1) then
                        if (.not. slot_defined(nt%args(i)%bank, s)) &
                            call fail('argument "'//nt%args(i)%name//'" of native procedure "'//nt%name// &
                                      '" is undefined')
                    end if
                    select case (nt%args(i)%bank)
                    case (BANK_INT); argv(i) = c_loc(ib(s))
                    case (BANK_REAL); argv(i) = c_loc(rb(s))
                    case (BANK_COMPLEX); argv(i) = c_loc(zb(s))
                    case default; argv(i) = c_loc(lb(s))
                    end select
                else
                    if (.not. arrs(s)%alloc) call not_allocated(s)
                    if (nt%args(i)%intent == 1 .and. arrs(s)%tracked) then
                        if (arrs(s)%ndef < arrs(s)%n) &
                            call fail('argument "'//nt%args(i)%name//'" of native procedure "'//nt%name// &
                                      '" has undefined elements')
                    end if
                    do j = 1, r
                        dims(nd + j) = arrs(s)%ext(j)
                    end do
                    nd = nd + r
                    if (arrs(s)%n == 0) then
                        argv(i) = c_loc(empty_target)
                    else
                        select case (arrs(s)%bank)
                        case (BANK_INT); argv(i) = c_loc(arrs(s)%iv(1))
                        case (BANK_REAL); argv(i) = c_loc(arrs(s)%rv(1))
                        case (BANK_COMPLEX); argv(i) = c_loc(arrs(s)%zv(1))
                        case default; argv(i) = c_loc(arrs(s)%lv(1))
                        end select
                    end if
                end if
            end do
            call native_call(idx, argv, dims)
            do i = 1, size(nt%args)
                if (nt%args(i)%intent == 1 .or. .not. c_associated(argv(i))) cycle
                s = nt%args(i)%store
                if (nt%args(i)%rank == 0) then
                    select case (nt%args(i)%bank)
                    case (BANK_INT); idf(s) = .true.
                    case (BANK_REAL); rdf(s) = .true.
                    case (BANK_COMPLEX); zdf(s) = .true.
                    case default; ldf(s) = .true.
                    end select
                else if (arrs(s)%tracked) then
                    call mark_all_defined(s)
                end if
            end do
        end associate
    end subroutine native_op

    logical function slot_defined(bank, s) result(ok)
        integer, intent(in) :: bank, s
        select case (bank)
        case (BANK_INT); ok = idf(s)
        case (BANK_REAL); ok = rdf(s)
        case (BANK_COMPLEX); ok = zdf(s)
        case default; ok = ldf(s)
        end select
    end function slot_defined

    ! ------------------------------------------------------------ vector loops
    !> Run the element loop starting at p (index slot idx, count slot cnt,
    !> exit target c, n elements) as a vector loop if it has a plan and its
    !> arrays and inputs are defined; false to run it element by element.
    logical function vector_loop(p, idx, cnt, c, n) result(done)
        !GCC$ ATTRIBUTES NOINLINE :: vector_loop
        integer, intent(in) :: p, idx, cnt, c
        integer(i8), intent(in) :: n
        integer :: id, j, ncol, what, op, k, d, a, b
        integer(i8) :: base, m, e, i
        real(dp) :: r, u, w
        real(sp) :: s4(VCH)
        integer(i8) :: x
        done = .false.
        if (p > size(vplan_of)) return
        if (vplan_of(p) == 0) vplan_of(p) = make_vplan(p, idx, c)
        id = vplan_of(p)
        if (id < 0) return
        associate (pl => vplans(id))
            ! Every array read must be completely defined, and every array
            ! written must be written whole; inputs must be defined.
            do j = 1, size(pl%ins)
                a = pl%ins(j)%a
                select case (pl%ins(j)%what)
                case (V_LOAD)
                    if (.not. arrs(a)%alloc .or. arrs(a)%bank /= BANK_REAL .or. arrs(a)%n < n) return
                    if (arrs(a)%tracked .and. arrs(a)%ndef < arrs(a)%n) return
                case (V_STORE)
                    if (.not. arrs(a)%alloc .or. arrs(a)%bank /= BANK_REAL .or. arrs(a)%n /= n) return
                end select
            end do
            ncol = size(pl%col_slot)
            do j = 1, ncol
                if (pl%col_in(j)) then
                    if (.not. rdf(pl%col_slot(j))) return
                end if
            end do
            do j = 1, size(pl%ints)
                if (.not. idf(pl%ints(j))) return
            end do
            do j = 1, size(pl%accs)
                if (.not. rdf(pl%accs(j))) return
            end do
            if (allocated(vwork)) then
                if (size(vwork, dim=2) < ncol) deallocate (vwork)
            end if
            if (.not. allocated(vwork)) allocate (vwork(VCH, max(ncol, 8)))
            do j = 1, ncol
                if (pl%col_in(j)) vwork(:, j) = rb(pl%col_slot(j))
            end do
            m = 0
            do base = 0, n - 1, VCH
                m = min(int(VCH, kind=i8), n - base)
                do j = 1, size(pl%ins)
                    what = pl%ins(j)%what
                    op = pl%ins(j)%op; k = pl%ins(j)%k
                    d = pl%ins(j)%d; a = pl%ins(j)%a; b = pl%ins(j)%b
                    select case (what)
                    case (V_LOAD)
                        vwork(1:m, d) = arrs(a)%rv(base + 1:base + m)
                    case (V_STORE)
                        arrs(a)%rv(base + 1:base + m) = vwork(1:m, b)
                    case (V_MOV)
                        do i = 1, m
                            vwork(i, d) = vwork(i, a)
                        end do
                    case (V_BIN)
                        select case (op)
                        case (OP_RADD)
                            do i = 1, m
                                vwork(i, d) = vwork(i, a) + vwork(i, b)
                            end do
                        case (OP_RSUB)
                            do i = 1, m
                                vwork(i, d) = vwork(i, a) - vwork(i, b)
                            end do
                        case (OP_RMUL)
                            do i = 1, m
                                vwork(i, d) = vwork(i, a)*vwork(i, b)
                            end do
                        case (OP_RDIV)
                            do i = 1, m
                                vwork(i, d) = vwork(i, a)/vwork(i, b)
                            end do
                        case (OP_RPOW)
                            do i = 1, m
                                u = vwork(i, a); w = vwork(i, b)
                                if (k == 4) then
                                    vwork(i, d) = real(real(u, kind=sp)**real(w, kind=sp), kind=dp)
                                else
                                    vwork(i, d) = u**w
                                end if
                            end do
                        case (OP_RMIN)
                            do i = 1, m
                                u = vwork(i, a); w = vwork(i, b)
                                vwork(i, d) = merge(w, u, w < u .or. ieee_is_nan(u))
                            end do
                        case (OP_RMAX)
                            do i = 1, m
                                u = vwork(i, a); w = vwork(i, b)
                                vwork(i, d) = merge(w, u, w > u .or. ieee_is_nan(u))
                            end do
                        case (OP_RSIGN)
                            do i = 1, m
                                vwork(i, d) = sign(vwork(i, a), vwork(i, b))
                            end do
                        case default
                            do i = 1, m
                                u = vwork(i, a); w = vwork(i, b)
                                if (k == 4) then
                                    vwork(i, d) = real(real_binary4(op, real(u, kind=sp), real(w, kind=sp), pl%ins(j)%c), kind=dp)
                                else
                                    vwork(i, d) = real_binary8(op, u, w, pl%ins(j)%c)
                                end if
                            end do
                        end select
                        if (k == 4) call round4(d, m)
                    case (V_POWI)
                        x = ib(b)
                        do i = 1, m
                            u = vwork(i, a)
                            if (k == 4) then
                                if (pl%ins(j)%c == 4) then
                                    vwork(i, d) = real(real(u, kind=sp)**int(x, kind=i4), kind=dp)
                                else
                                    vwork(i, d) = real(real(u, kind=sp)**x, kind=dp)
                                end if
                            else
                                if (pl%ins(j)%c == 4) then
                                    vwork(i, d) = u**int(x, kind=i4)
                                else
                                    vwork(i, d) = u**x
                                end if
                            end if
                        end do
                        if (k == 4) call round4(d, m)
                    case (V_UN)
                        select case (op)
                        case (OP_RNEG)
                            do i = 1, m
                                vwork(i, d) = -vwork(i, a)
                            end do
                        case (OP_RABS)
                            do i = 1, m
                                vwork(i, d) = abs(vwork(i, a))
                            end do
                        case (OP_RFUNC)
                            do i = 1, m
                                if (k == 4) then
                                    vwork(i, d) = real(real_func4(pl%ins(j)%c, real(vwork(i, a), kind=sp)), kind=dp)
                                else
                                    vwork(i, d) = real_func8(pl%ins(j)%c, vwork(i, a))
                                end if
                            end do
                        case default
                            ! OP_CVT_R_R
                            do i = 1, m
                                vwork(i, d) = vwork(i, a)
                            end do
                        end select
                        if (k == 4) call round4(d, m)
                    case (V_CVTI)
                        if (k == 4) then
                            vwork(1:m, d) = real(real(ib(a), kind=sp), kind=dp)
                        else
                            vwork(1:m, d) = real(ib(a), kind=dp)
                        end if
                    case (V_RAND)
                        if (k == 4) then
                            call random_number(s4(1:m))
                            vwork(1:m, d) = real(s4(1:m), kind=dp)
                        else
                            call random_number(vwork(1:m, d))
                        end if
                    case (V_ACC)
                        ! The accumulator is REAL slot d, summed in element order.
                        r = rb(d)
                        if (op == OP_RADD) then
                            if (k == 4) then
                                do i = 1, m
                                    r = real(real(r + vwork(i, a), kind=sp), kind=dp)
                                end do
                            else
                                do i = 1, m
                                    r = r + vwork(i, a)
                                end do
                            end if
                        else
                            if (k == 4) then
                                do i = 1, m
                                    r = real(real(r*vwork(i, a), kind=sp), kind=dp)
                                end do
                            else
                                do i = 1, m
                                    r = r*vwork(i, a)
                                end do
                            end if
                        end if
                        rb(d) = r
                    case (V_MINMAX)
                        r = rb(d)
                        if (op == OP_RGT) then
                            do i = 1, m
                                if (vwork(i, a) > r) r = vwork(i, a)
                            end do
                        else
                            do i = 1, m
                                if (vwork(i, a) < r) r = vwork(i, a)
                            end do
                        end if
                        rb(d) = r
                    end select
                end do
            end do
            ! The state the element loop leaves: written slots hold the last
            ! element's values; arrays written are completely defined.
            e = m
            do j = 1, ncol
                if (.not. pl%col_in(j)) then
                    rb(pl%col_slot(j)) = vwork(e, j)
                    rdf(pl%col_slot(j)) = .true.
                end if
            end do
            do j = 1, size(pl%logs)
                lb(pl%logs(j)) = .false.
                ldf(pl%logs(j)) = .true.
            end do
            do j = 1, size(pl%ins)
                if (pl%ins(j)%what == V_STORE) then
                    if (arrs(pl%ins(j)%a)%tracked) call mark_all_defined(pl%ins(j)%a)
                end if
            end do
        end associate
        ib(idx) = n
        ib(cnt) = n
        done = .true.
    end function vector_loop

    subroutine round4(col, m)
        integer, intent(in) :: col
        integer(i8), intent(in) :: m
        integer(i8) :: i
        do i = 1, m
            vwork(i, col) = real(real(vwork(i, col), kind=sp), kind=dp)
        end do
    end subroutine round4

    !> The plan of the element loop starting at p, or -1 if its body is not
    !> REAL arithmetic on the elements.
    integer function make_vplan(p, idx, c) result(id)
        integer, intent(in) :: p, idx, c
        integer, parameter :: MAXB = 200
        type(vins_t) :: ins(MAXB)
        integer :: rs(2*MAXB), ruse(2*MAXB), ints(MAXB), accs(MAXB), logs(MAXB)
        logical :: rread(2*MAXB), rwrite(2*MAXB), bad
        integer :: ni, nr, nint, nacc, nlog, q, last, op, d, a, b, cc, k, nrand, j
        type(vplan_t), allocatable :: tmp(:)
        id = -1
        if (c - 1 < p + 2 .or. c - 1 > prog%nc) return
        if (prog%op(c - 1) /= OP_ALOOP_NEXT) return
        if (prog%d(c - 1) /= p + 1 .or. prog%a(c - 1) /= idx) return
        last = c - 2
        if (last - p > MAXB) return
        ni = 0; nr = 0; nint = 0; nacc = 0; nlog = 0; nrand = 0
        bad = .false.
        q = p
        do while (q < last)
            q = q + 1
            op = prog%op(q); d = prog%d(q); a = prog%a(q); b = prog%b(q); cc = prog%c(q); k = prog%k(q)
            ni = ni + 1
            ins(ni) = vins_t(0, op, k, cc, 0, 0, 0)
            select case (op)
            case (OP_ALOAD)
                if (b /= idx) return
                ins(ni)%what = V_LOAD
                ins(ni)%a = a
                ins(ni)%d = rcol(d, .false.)
            case (OP_ASTORE)
                if (b /= idx) return
                ins(ni)%what = V_STORE
                ins(ni)%a = a
                ins(ni)%b = rcol(cc, .true.)
            case (OP_MOVR)
                ins(ni)%what = V_MOV
                ins(ni)%a = rcol(a, .true.)
                ins(ni)%d = rcol(d, .false.)
            case (OP_RADD, OP_RMUL)
                if (d == a .or. d == b) then
                    ! An accumulator: d = d + e (or e + d, the same).
                    if (a == b) return
                    ins(ni)%what = V_ACC
                    ins(ni)%a = rcol(merge(b, a, d == a), .true.)
                    ins(ni)%d = d
                    nacc = nacc + 1
                    accs(nacc) = d
                else
                    ins(ni)%what = V_BIN
                    ins(ni)%a = rcol(a, .true.)
                    ins(ni)%b = rcol(b, .true.)
                    ins(ni)%d = rcol(d, .false.)
                end if
            case (OP_RSUB, OP_RDIV, OP_RPOW, OP_RMIN, OP_RMAX, OP_RSIGN, OP_RMOD, OP_RMODULO, OP_RATAN2, &
                  OP_RATAN2D, OP_RATAN2PI)
                ins(ni)%what = V_BIN
                ins(ni)%a = rcol(a, .true.)
                ins(ni)%b = rcol(b, .true.)
                ins(ni)%d = rcol(d, .false.)
            case (OP_RPOWI)
                ins(ni)%what = V_POWI
                ins(ni)%a = rcol(a, .true.)
                ins(ni)%b = b
                call add_int(b)
                ins(ni)%d = rcol(d, .false.)
            case (OP_RNEG, OP_RABS, OP_RFUNC, OP_CVT_R_R)
                ins(ni)%what = V_UN
                ins(ni)%a = rcol(a, .true.)
                ins(ni)%d = rcol(d, .false.)
            case (OP_CVT_I_R)
                ins(ni)%what = V_CVTI
                ins(ni)%a = a
                call add_int(a)
                ins(ni)%d = rcol(d, .false.)
            case (OP_CALL_INTRINSIC)
                if (cc /= S_RANDOM_NUMBER) return
                ! One per loop: values are drawn in element order.
                nrand = nrand + 1
                if (nrand > 1) return
                ins(ni)%what = V_RAND
                ins(ni)%d = rcol(d, .false.)
            case (OP_RGT, OP_RLT)
                ! MAXVAL or MINVAL: if (e > acc) acc = e, as compare, jump, move.
                if (q + 2 > last) return
                if (prog%op(q + 1) /= OP_JMPF .or. prog%a(q + 1) /= d .or. prog%b(q + 1) /= q + 3) return
                if (prog%op(q + 2) /= OP_MOVR .or. prog%d(q + 2) /= b .or. prog%a(q + 2) /= a) return
                if (a == b) return
                ins(ni)%what = V_MINMAX
                ins(ni)%a = rcol(a, .true.)
                ins(ni)%d = b
                nacc = nacc + 1
                accs(nacc) = b
                nlog = nlog + 1
                logs(nlog) = d
                q = q + 2
            case default
                return
            end select
            if (bad) return
        end do
        ! A slot read before it is written in the body would carry a value from
        ! one element to the next: only accumulators may, and they may not be
        ! used otherwise.
        do j = 1, nr
            if (rread(j) .and. rwrite(j)) return
        end do
        do j = 1, nacc
            if (any(rs(1:nr) == accs(j))) return
            if (count(accs(1:nacc) == accs(j)) > 1) return
        end do
        do j = 1, nint
            if (ints(j) == idx) return
        end do
        do j = 1, nlog
            if (count(logs(1:nlog) == logs(j)) > 1) return
        end do
        if (.not. allocated(vplans)) allocate (vplans(16))
        if (nvplans == size(vplans)) then
            allocate (tmp(2*nvplans))
            tmp(1:nvplans) = vplans(1:nvplans)
            call move_alloc(tmp, vplans)
        end if
        nvplans = nvplans + 1
        id = nvplans
        vplans(id)%ins = ins(1:ni)
        vplans(id)%col_slot = rs(1:nr)
        vplans(id)%col_in = rread(1:nr)
        vplans(id)%ints = ints(1:nint)
        vplans(id)%accs = accs(1:nacc)
        vplans(id)%logs = logs(1:nlog)
    contains
        !> The column of REAL slot s, which the operation reads or writes.
        integer function rcol(s, reading) result(col)
            integer, intent(in) :: s
            logical, intent(in) :: reading
            do col = 1, nr
                if (rs(col) == s) exit
            end do
            if (col > nr) then
                if (nr == size(rs)) then
                    bad = .true.
                    col = 1
                    return
                end if
                nr = nr + 1
                rs(nr) = s
                ! Whether the first use reads it.
                rread(nr) = reading
                rwrite(nr) = .false.
                ruse(nr) = 0
            end if
            if (.not. reading) rwrite(col) = .true.
            ruse(col) = ruse(col) + 1
        end function rcol

        subroutine add_int(s)
            integer, intent(in) :: s
            nint = nint + 1
            ints(nint) = s
        end subroutine add_int
    end function make_vplan

    ! ------------------------------------------------------------ STOP
    subroutine do_stop(is_error, how, a, quiet)
        !GCC$ ATTRIBUTES NOINLINE :: do_stop
        logical, intent(in) :: is_error, quiet
        integer, intent(in) :: how, a
        character(:), allocatable :: word
        integer :: code
        if (is_error) then
            word = 'ERROR STOP'
            code = 1
            failing = .true.
        else
            word = 'STOP'
            code = 0
        end if
        flush (output_unit)
        if (quiet) then
            ! (QUIET=.true.: the status alone.)
            if (how == 1) code = int(geti(a))
            call quit(code)
        end if
        select case (how)
        case (1)
            code = int(geti(a))
            write (error_unit, '(a)') word//' '//int_str(int(code, kind=i8))
        case (2)
            write (error_unit, '(a)') word//' '//getc(a)
        case default
            if (is_error) write (error_unit, '(a)') word
        end select
        call quit(code)
    end subroutine do_stop

    !> PAUSE, as gfortran: the code and a prompt on standard error, then a
    !> line of standard input; "go" resumes, anything else (or the end of
    !> the input) ends the program, with status 0 and no message.
    subroutine do_pause(how, a)
        !GCC$ ATTRIBUTES NOINLINE :: do_pause
        integer, intent(in) :: how, a
        character(len=256) :: line
        integer :: ios
        flush (output_unit)
        select case (how)
        case (1)
            write (error_unit, '(a)') 'PAUSE '//int_str(geti(a))
        case (2)
            write (error_unit, '(a)') 'PAUSE '//getc(a)
        case default
            write (error_unit, '(a)') 'PAUSE '
        end select
        write (error_unit, '(a)') 'To resume execution, type go.  Other input will terminate the job.'
        read (5, '(a)', iostat=ios) line
        if (ios == 0) then
            if (trim(line) == 'go') then
                write (error_unit, '(a)') 'RESUMED'
                return
            end if
        end if
        call quit(0)
    end subroutine do_pause

end module sf_vm
