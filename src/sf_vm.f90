! SPDX-License-Identifier: MIT
! Bytecode interpreter.
!
! INTEGER arithmetic is checked: overflow, division by zero and conversions out
! of range are runtime errors. REAL arithmetic follows IEEE rules, as compiled
! code does. REAL(4) results are rounded to REAL(4) after each operation; for
! + - * / and sqrt, rounding the REAL(8) result gives the correctly rounded
! REAL(4) result. Reading a variable that has not been defined is an error.
module sf_vm
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use sf_base
    use sf_bytecode
    use sf_listfmt
    implicit none
    private
    public :: vm_run, ib, rb, lb

    integer(i8), allocatable :: ib(:)
    real(dp), allocatable :: rb(:)
    logical, allocatable :: lb(:)
    logical, allocatable :: idf(:), rdf(:), ldf(:)

    integer(i8), parameter :: MIN4 = -2147483648_i8, MAX4 = 2147483647_i8
    integer(i8), parameter :: MAX8 = huge(1_i8), MIN8 = -huge(1_i8) - 1_i8

    ! In constant mode (compile-time evaluation), errors are source errors.
    logical :: constant_mode = .false.
    integer :: pc

contains

    subroutine vm_run(start, const_eval)
        integer, intent(in) :: start
        logical, intent(in) :: const_eval
        integer(i8) :: x, y, r
        real(dp) :: u, w
        integer :: op, d, a, b, c, k
        character(:), allocatable :: record
        logical :: first_item, prev_string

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

        record = ''
        first_item = .true.
        prev_string = .false.
        pc = start - 1
        do
            pc = pc + 1
            op = prog%op(pc)
            d = prog%d(pc); a = prog%a(pc); b = prog%b(pc); c = prog%c(pc); k = prog%k(pc)
            select case (op)
            case (OP_HALT)
                return
            case (OP_JMP)
                pc = a - 1
            case (OP_JMPF)
                if (.not. getl(a)) pc = b - 1
            case (OP_JMPT)
                if (getl(a)) pc = b - 1
            case (OP_MOVI)
                ib(d) = geti(a); idf(d) = .true.
            case (OP_MOVR)
                rb(d) = getr(a); rdf(d) = .true.
            case (OP_MOVL)
                lb(d) = getl(a); ldf(d) = .true.

            ! ---------------------------------------------------- INTEGER
            case (OP_IADD)
                x = geti(a); y = geti(b)
                if (k == 4) then
                    r = x + y
                    if (r > MAX4 .or. r < MIN4) call overflow()
                else
                    if ((y > 0 .and. x > MAX8 - y) .or. (y < 0 .and. x < MIN8 - y)) call overflow()
                    r = x + y
                end if
                call seti(d, r)
            case (OP_ISUB)
                x = geti(a); y = geti(b)
                if (k == 4) then
                    r = x - y
                    if (r > MAX4 .or. r < MIN4) call overflow()
                else
                    if ((y < 0 .and. x > MAX8 + y) .or. (y > 0 .and. x < MIN8 + y)) call overflow()
                    r = x - y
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
                    call setr(d, real(real(u, sp)**real(w, sp), dp), 4)
                else
                    call setr(d, u**w, 8)
                end if
            case (OP_RPOWI)
                ! c = kind of the INTEGER exponent
                u = getr(a); x = geti(b)
                if (k == 4) then
                    if (c == 4) then
                        call setr(d, real(real(u, sp)**int(x, i4), dp), 4)
                    else
                        call setr(d, real(real(u, sp)**x, dp), 4)
                    end if
                else
                    if (c == 4) then
                        call setr(d, u**int(x, i4), 8)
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
            case (OP_RMOD, OP_RMODULO, OP_RATAN2)
                u = getr(a); w = getr(b)
                if (k == 4) then
                    call setr(d, real(real_binary4(op, real(u, sp), real(w, sp)), dp), 4)
                else
                    call setr(d, real_binary8(op, u, w), 8)
                end if
            case (OP_RFUNC)
                u = getr(a)
                if (k == 4) then
                    call setr(d, real(real_func4(c, real(u, sp)), dp), 4)
                else
                    call setr(d, real_func8(c, u), 8)
                end if

            ! ---------------------------------------------------- conversions
            case (OP_CVT_I_I)
                x = geti(a)
                if (k == 4 .and. (x > MAX4 .or. x < MIN4)) &
                    call fail('INTEGER value '//int_str(x)//' does not fit in INTEGER(4)')
                call seti(d, x)
            case (OP_CVT_I_R)
                x = geti(a)
                if (k == 4) then
                    call setr(d, real(real(x, sp), dp), 4)
                else
                    call setr(d, real(x, dp), 8)
                end if
            case (OP_CVT_R_R)
                call setr(d, getr(a), k)
            case (OP_CVT_R_I)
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
                if (geti(a) <= 0) pc = b - 1
            case (OP_DO_NEXT)
                ! a = trip count, b = DO variable, c = step; jump to d while trips remain
                ib(a) = ib(a) - 1
                x = geti(b); y = geti(c)
                if (add_overflows(x, y, k)) then
                    ! Only possible after the last iteration; the final value is not representable.
                    idf(b) = .false.
                else
                    ib(b) = x + y
                end if
                if (ib(a) > 0) pc = d - 1

            ! ---------------------------------------------------- output
            case (OP_PRINT_BEGIN)
                record = ''
                first_item = .true.
                prev_string = .false.
            case (OP_PRINT_INT)
                record = record//' '//ld_integer(geti(a), k)
                first_item = .false.; prev_string = .false.
            case (OP_PRINT_REAL)
                record = record//' '//ld_real(getr(a), k)
                first_item = .false.; prev_string = .false.
            case (OP_PRINT_LOGICAL)
                record = record//' '//ld_logical(getl(a))
                first_item = .false.; prev_string = .false.
            case (OP_PRINT_STR)
                if (first_item .or. .not. prev_string) record = record//' '
                record = record//prog%strings(a)%s
                first_item = .false.; prev_string = .true.
            case (OP_PRINT_END)
                write (output_unit, '(a)') record

            ! ---------------------------------------------------- STOP
            case (OP_STOP)
                ! d = 1 for ERROR STOP; k = 0 none, 1 INTEGER code in slot a, 2 string a
                call do_stop(d == 1, k, a)
            case (OP_CALL_INTRINSIC)
                call call_intrinsic(c, d, k)
            case default
                call fail('internal error: unknown opcode '//int_str(int(op, i8)))
            end select
        end do
    end subroutine vm_run

    ! ------------------------------------------------------------ intrinsic subroutines
    ! The host compiler's own routines are called with arguments of the
    ! program's kinds, so results (and the random number sequence) are the same
    ! as in a program compiled by that compiler.
    subroutine call_intrinsic(which, s, k)
        integer, intent(in) :: which, s, k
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
                x8 = real(x4, dp)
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
        case default
            call fail('internal error: unknown intrinsic subroutine')
        end select
    end subroutine call_intrinsic

    ! ------------------------------------------------------------ slot access
    integer(i8) function geti(s)
        integer, intent(in) :: s
        if (.not. idf(s)) call undefined(prog%iname(s)%s)
        geti = ib(s)
    end function geti

    real(dp) function getr(s)
        integer, intent(in) :: s
        if (.not. rdf(s)) call undefined(prog%rname(s)%s)
        getr = rb(s)
    end function getr

    logical function getl(s)
        integer, intent(in) :: s
        if (.not. ldf(s)) call undefined(prog%lname(s)%s)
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
            rb(s) = real(real(v, sp), dp)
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

    ! ------------------------------------------------------------ errors
    subroutine fail(msg)
        character(*), intent(in) :: msg
        if (constant_mode) then
            call die(prog%line(pc), prog%col(pc), 'in a constant expression: '//msg, EXIT_SOURCE_ERROR)
        end if
        call die(prog%line(pc), prog%col(pc), msg, EXIT_RUNTIME_ERROR)
    end subroutine fail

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

    ! ------------------------------------------------------------ INTEGER helpers
    logical function add_overflows(x, y, k)
        integer(i8), intent(in) :: x, y
        integer, intent(in) :: k
        if (k == 4) then
            add_overflows = x + y > MAX4 .or. x + y < MIN4
        else
            add_overflows = (y > 0 .and. x > MAX8 - y) .or. (y < 0 .and. x < MIN8 - y)
        end if
    end function add_overflows

    integer(i8) function negate(x, k)
        integer(i8), intent(in) :: x
        integer, intent(in) :: k
        if ((k == 4 .and. x == MIN4) .or. (k == 8 .and. x == MIN8)) call overflow()
        negate = -x
    end function negate

    integer(i8) function checked_mul(x, y, k) result(r)
        integer(i8), intent(in) :: x, y
        integer, intent(in) :: k
        if (k == 4) then
            r = x*y      ! cannot overflow int64 for INTEGER(4) operands
            if (r > MAX4 .or. r < MIN4) call overflow()
            return
        end if
        if (x == 0 .or. y == 0) then
            r = 0
            return
        end if
        if (x > 0) then
            if (y > 0) then
                if (x > MAX8/y) call overflow()
            else
                if (y < MIN8/x) call overflow()
            end if
        else
            if (y > 0) then
                if (x < MIN8/y) call overflow()
            else
                if (x < MAX8/y) call overflow()
            end if
        end if
        r = x*y
    end function checked_mul

    ! Fortran INTEGER exponentiation: a negative power gives 1/(x**-n) truncated.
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

    ! Convert an integral REAL value to INTEGER(k), diagnosing NaN and range.
    integer(i8) function real_to_int(v, k) result(r)
        real(dp), intent(in) :: v
        integer, intent(in) :: k
        real(dp) :: lo, hi
        if (k == 4) then
            lo = -2.0_dp**31; hi = 2.0_dp**31
        else
            lo = -2.0_dp**63; hi = 2.0_dp**63
        end if
        if (ieee_is_nan(v) .or. v < lo .or. v >= hi) &
            call fail('REAL value is out of range for INTEGER('//int_str(int(k, i8))//')')
        r = int(v, i8)
    end function real_to_int

    ! ------------------------------------------------------------ REAL helpers
    real(sp) function real_binary4(op, x, y) result(r)
        integer, intent(in) :: op
        real(sp), intent(in) :: x, y
        select case (op)
        case (OP_RMOD); r = mod(x, y)
        case (OP_RMODULO); r = modulo(x, y)
        case default; r = atan2(x, y)
        end select
    end function real_binary4

    real(dp) function real_binary8(op, x, y) result(r)
        integer, intent(in) :: op
        real(dp), intent(in) :: x, y
        select case (op)
        case (OP_RMOD); r = mod(x, y)
        case (OP_RMODULO); r = modulo(x, y)
        case default; r = atan2(x, y)
        end select
    end function real_binary8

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
        case default; r = anint(x)
        end select
    end function real_func4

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
        case default; r = anint(x)
        end select
    end function real_func8

    ! ------------------------------------------------------------ STOP
    subroutine do_stop(is_error, how, a)
        logical, intent(in) :: is_error
        integer, intent(in) :: how, a
        character(:), allocatable :: word
        integer :: code
        if (is_error) then
            word = 'ERROR STOP'
            code = 1
        else
            word = 'STOP'
            code = 0
        end if
        flush (output_unit)
        select case (how)
        case (1)
            code = int(geti(a))
            write (error_unit, '(a)') word//' '//int_str(int(code, i8))
        case (2)
            write (error_unit, '(a)') word//' '//prog%strings(a)%s
        case default
            if (is_error) write (error_unit, '(a)') word
        end select
        call quit(code)
    end subroutine do_stop

end module sf_vm
