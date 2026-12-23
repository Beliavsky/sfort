# gfortran's extension intrinsics and their standard forms

gfortran has intrinsic procedures that are not in the Fortran standard:
`RAND`, `IARGC`, `GETARG`, `CALL EXIT`, `ETIME` and others, many from
Unix Fortran 77 compilers. Old code uses them a lot. This page gives the
standard Fortran for each one, and says what sfort does with it.

## How sfort handles them

- **Translated.** An extension with an exact standard equivalent is
  rewritten into that equivalent before it is compiled. `--emit-fortran`
  and `--compile` therefore write standard Fortran for it.
- **Implemented.** An extension without an exact equivalent runs as
  gfortran runs it. `RAND` and `IRAND` give gfortran's numbers bit for bit,
  so output matches. The backend keeps the call, which gfortran compiles.
- **Not supported.** sfort reports an error that names the standard
  replacement, for example `the GNU extension "flush" is not supported;
  the standard has the FLUSH statement`.
- **Under `-std=`**, every one of them is an error that names the
  replacement:

  ```
  legacy.f90:6:11: error: intrinsic "iargc" (a GNU extension; the standard has
  COMMAND_ARGUMENT_COUNT) is not standard Fortran, not allowed with -std=f2018
  ```
- **Your own names win.** A procedure, variable or array of the program
  with one of these names (`and`, `exit`, `time`, `rand`, ...) is the
  program's own, as in gfortran. Nothing is rewritten.

## Translating a program

```sh
sfort --emit-fortran legacy.f90 -o legacy_std.f90
```

This GNU-style program

```fortran
program legacy
  implicit none
  character(len=80) :: name, home
  integer :: nargs, flags
  double precision :: total
  nargs = iargc()
  if (nargs < 1) then
    write (*, *) 'usage: legacy name'
    call exit(2)
  end if
  call getarg(1, name)
  call getenv('HOME', home)
  flags = or(lshift(1, 4), and(nargs, 7))
  total = dfloat(lnblnk(name)) / 2
  write (*, *) name(1:lnblnk(name)), total, flags, xor(nargs > 1, .true.)
  call flush(6)
end program legacy
```

becomes

```fortran
program legacy
    implicit none
    character(len=80) :: name, home
    integer :: nargs, flags
    double precision :: total
    nargs = command_argument_count()
    if (nargs < 1) then
        write (*, *) 'usage: legacy name'
        stop 2, quiet=.true.
    end if
    call get_command_argument(1, name)
    call get_environment_variable('HOME', home)
    flags = ior(shiftl(1, 4), iand(nargs, 7))
    total = dble(len_trim(name))/2
    write (*, *) name(1:len_trim(name)), total, flags, nargs > 1 .neqv. .true.
    flush (unit=6)
end program legacy
```

The result compiles with `gfortran -std=f2018` and gives the same output
and exit status as the original. Note that `STOP` with `QUIET=` is Fortran
2018.

## The extensions

"sfort" is what sfort does without `-std=`. Extensions not listed are
unknown to sfort, and so are reported as unknown procedures.

### Translated

| GNU | Standard Fortran | Notes |
|---|---|---|
| `iargc()` | `command_argument_count()` (F2003) | A type declaration of the name, `integer iargc`, as old programs have, gives the function its type: it stays the function, as in gfortran (so for the other functions here) |
| `call getarg(pos, value)` | `call get_command_argument(pos, value)` (F2003) | Keyword `POS=` becomes `NUMBER=`. Argument 0 is the program's name in both |
| `call getenv(name, value)` | `call get_environment_variable(name, value)` (F2003) | `value` is blank when the variable is not set, in both |
| `lnblnk(s)` | `len_trim(s)` (F90) | |
| `lgamma(x)`, `algama(x)`, `dlgama(x)` | `log_gamma(x)` (F2008) | |
| `imag(z)`, `imagpart(z)`, `realpart(z)` | `aimag(z)`, `aimag(z)`, `real(z)` (F77) | Of the kind of `z` |
| `dgamma(x)` | `gamma(x)` (F2008) | |
| `complex(x, y)` | `cmplx(x, y, kind(x + y))` (F90) | Of the kind of the more precise REAL argument (default COMPLEX for two INTEGERs), as gfortran's manual says. gfortran itself (17.0) gives the kind of X when X is REAL: `complex(1.0, 2.1d0)` is COMPLEX(4) there, COMPLEX(8) in sfort |
| `besj0(x)`, `besj1(x)`, `besjn(n, x)`, `besy0(x)`, `besy1(x)`, `besyn(n, x)`, and the `dbes` forms | `bessel_j0(x)`, `bessel_j1(x)`, `bessel_jn(n, x)`, `bessel_y0(x)`, `bessel_y1(x)`, `bessel_yn(n, x)` (F2008) | |
| `dfloat(i)` | `dble(i)` (F77) | |
| `sizeof(x)` | `storage_size(x, 8)/8 * product(shape(x, kind=8))` (F2008) | The bytes of `x`, an INTEGER(8), of its declared type (sfort's own storage is not counted); not of an assumed-size array |
| `dreal(z)` | `real(z)` (F77) | Of a `COMPLEX(8)` `z`, a `REAL(8)` |
| `cdabs(z)`, `zabs(z)`; `cdsqrt`, `cdexp`, `cdlog`, `cdsin`, `cdcos` and their `z` forms | `abs(z)`; `sqrt`, `exp`, `log`, `sin`, `cos` (F77) | Specific names for a `COMPLEX(8)` `z`, as `cabs` ... `ccos` are for `COMPLEX(4)` |
| `lshift(i, n)` | `shiftl(i, n)` (F2008) | |
| `rshift(i, n)` | `shifta(i, n)` (F2008) | `RSHIFT` is an arithmetic shift: it copies the sign bit in. `SHIFTR`, the logical shift, fills with zeros |
| `and(i, j)`, `or(i, j)`, `xor(i, j)` of INTEGERs | `iand(i, j)`, `ior(i, j)`, `ieor(i, j)` (F90) | |
| `and(p, q)`, `or(p, q)`, `xor(p, q)` of LOGICALs | `p .and. q`, `p .or. q`, `p .neqv. q` | |
| `call exit(status)` | `stop status, quiet=.true.` (F2018) | Before F2018, `stop status` also prints `STOP status`. `call exit` without a status is `stop` |
| `call flush(unit)` | `flush (unit)` (F2003) | `call flush()` with no unit flushes every unit and has no single equivalent; sfort reports it as not supported |

### Implemented

| GNU | Standard Fortran | Notes |
|---|---|---|
| `rand([flag])`, `irand([flag])`, `call srand(seed)` | `call random_number(x)`; `call random_seed(put=seeds)` or `call random_init(...)` (F2018) | sfort gives libgfortran's numbers, from Park and Miller's minimal standard generator: `irand` is the next state, `16807*s mod (2**31-1)`. A `flag` of 1 restarts the sequence and any other nonzero value seeds it. `srand(0)` selects the default seed. The standard generator gives other numbers, so a program that prints random values gives different output when translated. See the example below |
| `isnan(x)` | `ieee_is_nan(x)` (F2003, `use ieee_arithmetic`) | |
| `dimag(z)`, `dconjg(z)` | `aimag(z)`, `conjg(z)` (F77) | |
| `dcmplx(x, y)` | `cmplx(x, y, kind=kind(1d0))` (F90) | Without `KIND=`, `CMPLX` gives a default COMPLEX even of DOUBLE PRECISION arguments |
| `call system(command [, status])` | `call execute_command_line(command, exitstat=status)` (F2008) | gfortran's `status` outside Windows is the C library's wait status, the exit status times 256 |
| `call getcwd(c [, status])` | None. `call get_environment_variable('PWD', c)` works on POSIX shells | |
| `call backtrace()` | None | |
| `etime(t)`, `call etime(t, total)`, `second()`, `call second(total)` | `call cpu_time(total)` (F95) | `t(1)` is the user and `t(2)` the system CPU time, in seconds; the result is their sum. `CPU_TIME` gives only a total |
| `dtime(t)`, `call dtime(t, total)` | The difference between two calls of `cpu_time` | As ETIME, but since the last DTIME. gfortran 17 crashes in it on Windows (see [compiler-bugs.md](compiler-bugs.md)) |
| `time()`, `time8()` | `call system_clock(count, count_rate)` for intervals. For the date, `date_and_time` | Seconds since 1970 (UTC), as default INTEGER or INTEGER(8) |
| `ctime(t)`, `call ctime(t, s)`, `fdate()`, `call fdate(s)` | `call date_and_time(date, time, zone)`, formatted as needed | Time `t` (now, for FDATE) as C's `ctime` writes it, in 24 characters: `Wed Dec 16 08:04:38 2026` |
| `call itime(v)` | `call date_and_time(values=dt)`: `dt(5:7)` | Hour, minute and second |
| `call idate(v)` | `call date_and_time(values=dt)`: `dt(3)`, `dt(2)`, `dt(1)` | Day, month and year |
| `call ltime(t, v)`, `call gmtime(t, v)` | `call date_and_time(values=dt)`, for now only. `dt(4)` is the offset from UTC in minutes | The 9 fields of C's `struct tm` for time `t`, local or UTC: second, minute, hour, day, month from 0, year less 1900, weekday from 0 (Sunday), day of the year from 0, daylight saving (1, 0). Local times follow the system's time zone, with daylight saving, as gfortran's do. The standard has no conversion from a time to a date |
| `call sleep(n)` | None. `call execute_command_line('sleep n')` on POSIX systems, or a loop on `system_clock` | `n` seconds |
| `call abort()` | `error stop` (F2008) | `Program aborted.` and sfort's backtrace on standard error, then C's `abort`, so the exit status is gfortran's |
| `loc(x)` | `transfer(c_loc(x), 0_c_intptr_t)` (F2003, `use iso_c_binding`); `x` needs TARGET | The address of `x`, INTEGER(8): of sfort's storage, scaled so that elements are their size in bytes apart, as in gfortran, and names of the same storage have the same LOC. An array element passed to a scalar dummy is copied in and out, so its LOC there differs from the element's. Not of derived-type objects |

### Not supported

`call flush()` without a unit is reported as not supported. Its standard
form is a `flush (u)` statement for each open unit. These have no
counterpart in sfort, and no exact one in the standard:

| GNU | Standard Fortran |
|---|---|
| `malloc`, `free` | ALLOCATABLE variables, `allocate` and `deallocate` |
| `access(file, mode)` | `inquire (file=file, exist=there)` for existence only |
| `unlink(file)` | `open (newunit=u, file=file)` then `close (u, status='delete')` |
| `rename`, `chdir`, `getpid`, `hostnm`, `kill`, `signal`, `stat` | None; `execute_command_line` for some |
| `fseek`, `ftell`, `fget`, `fput` | `access='stream'` files with `pos=` in READ, WRITE and INQUIRE (F2003) |

## Example: RAND and its standard replacement

gfortran's generator in the program

```fortran
call srand(12345)
do i = 1, n
  x = rand()
end do
```

becomes, in standard Fortran,

```fortran
integer :: k
integer, allocatable :: seed(:)
call random_seed(size=k)
allocate (seed(k))
seed = 12345
call random_seed(put=seed)
do i = 1, n
  call random_number(x)
end do
```

The numbers differ: the standard leaves the generator to the compiler. A
program that must reproduce gfortran's `RAND` sequence everywhere can carry
the generator itself:

```fortran
!> gfortran's IRAND and RAND: Park and Miller's generator, as libgfortran
!> computes it, for seeds from SRAND or FLAG greater than or equal to 0.
module gnu_rand_m
  use iso_fortran_env, only: int64
  implicit none
  integer(int64), private :: state = 1
contains
  subroutine srand_std(seed)
    integer, intent(in) :: seed
    state = merge(int(seed, int64), 123459876_int64, seed /= 0)
  end subroutine
  integer function irand_std()
    state = mod(16807_int64*state, 2147483647_int64)
    irand_std = int(state)
  end function
  real function rand_std()
    ! (The number less one, its low 9 bits cleared, over 2**31.)
    rand_std = real(iand(int(irand_std(), int64) - 1, not(511_int64)))/2147483648.0
  end function
end module gnu_rand_m
```

## See also

- [fortitude's rule PORT061](https://fortitude.readthedocs.io/en/stable/rules/non-portable-intrinsic-procedure/)
  (non-portable intrinsic procedures).
- gfortran's manual, "Intrinsic Procedures", which marks each one as GNU
  extension or standard.
- `tests/programs/gnu_rand.f90` and `gnu_standard_forms.f90` check these
  translations against gfortran.
