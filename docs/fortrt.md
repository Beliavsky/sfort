# fortrt: could sfort use it?

Notes of 2026-12-27, to revisit as fortrt grows.
[fortrt](https://github.com/lazy-fortran/fortrt) (local clone
`c:\fortran\public_domain\github\fortrt`, commit a919e98, version 0.1.0) is a
run-time library for Fortran compilers, written in Fortran, under the MIT
license. It is the run-time library of ffc.

## Useful: REAL values to text and back

sfort gets the digits of a REAL from an internal WRITE to gfortran's
run-time library: one per value, in list-directed output and in F, E, ES,
EN and G editing. Since 2026-12-28 that is the only call: sfort lays out the
rest itself, and writes INTEGERs (list-directed, and I editing) without the
library. Times on this machine, best of five runs of 200,000 internal
WRITEs (`write (buf, *) x`, `write (buf, '(es14.6)') x`):

| | list-directed REAL(8) | list-directed INTEGER | `es14.6` |
|---|---|---|---|
| sfort, before 2026-12-28 | 2.56 s | 1.88 s | 2.51 s |
| sfort, since | 2.19 s | 1.79 s | 2.54 s |
| gfortran -O2 | 1.39 s | 1.30 s | |

gfortran's program is little more than the library call, so each call costs
about 7 µs: the call that remains is more than half of sfort's time for
such output (a loop without the WRITE takes sfort about 0.9 s). (Measured 2026-12-27 while the machine was
short of memory, every call cost about 20 µs; those times were wrong.)

fortrt's `fortrt_number` (`write_number`, `write_fixed`,
`write_scientific`, `read_number`) does these conversions as plain function
calls: 75 ns to text and 40 ns from text for a `real64`, by its README's
benchmark (gfortran's library: 830 ns and 530 ns).

The output would match gfortran's:
- Both are correctly rounded, so the digits are the same.
- For exact ties, gfortran's default rounds half to even (`f4.2` of 0.125
  prints 0.12, checked with gfortran 16), which is fortrt's only mode.

What it doesn't cover, so the current code stays for these:
- the other rounding modes: `ROUND=` and the RU, RD, RZ, RC and RP
  edit descriptors (`rc, f4.2` of 0.125 prints 0.13);
- REAL(16): fortrt has only `real32` and `real64`.

`fortrt_number.f90` uses only `fortrt_powers_of_ten.f90` (about 1,450 lines
together). Copying the two files into `src/`, with their copyright notice,
would keep sfort free of fpm dependencies: its release builds on three
platforms need nothing outside the repository.

The trial proposed:
1. Use fortrt for the digits in list-directed and E/F/G/ES/EN output of
   REAL(4) and REAL(8) in the default rounding mode, and for list-directed and
   formatted input of them, keeping the current code for the other modes
   and REAL(16).
2. Check that the output matches gfortran: the test suite, plus a
   comparison over a few million random bit patterns, with zeros,
   subnormals and ties.
3. Time the programs above before and after. At most the remaining
   library call per REAL, more than half of the time, would be saved.

## Not useful, as of version 0.1.0

- **Correctly rounded `exp`, `log`, `sin`, `x**y` and so on**
  (`fortrt_elementary`, `fortrt_mathematics`). sfort's tests pass only when
  its output matches gfortran's byte for byte, and gfortran calls the C
  library, whose results are sometimes off by a last bit. Correctly
  rounded results would differ from gfortran's exactly there. At most they
  could go behind an option, for output identical on every platform.
- **IEEE, GNU intrinsics, I/O, units, system** (`fortrt_ieee`, `fortrt_gnu`,
  `fortrt_transfer`, `fortrt_units`, `fortrt_system`, `fortrt_random`,
  `fortrt_clock`, `fortrt_command`). The README says these work only in
  programs built by ffc, which supplies the memory and the system calls. So
  they don't fill the IEEE and `rename` gaps that block building sfort with
  lfortran (see `lfortran_bugs_20261227_suite.md`).
- **`reshape`, `transpose`, `pack`, the shift functions** (`fortrt_shapes`):
  the VM has its own, working on its own storage.
- **`sinpi` and the other half-revolution functions**: `sf_pi_math.F90` is
  already correctly rounded, and the interpreter's own cost per call
  dominates.

## To check when revisiting

- Whether fortrt has rounding modes other than half to even, and REAL(16)
  (or REAL(10)).
- Whether its IEEE and GNU modules work outside ffc.
- Whether `fortrt_edit` (values as edit descriptors show them, including
  `sign=`, `decimal=` and the P scale factor) matches gfortran's field
  layout closely enough to replace more of `sf_format.f90`.
- Its version, and how often its interfaces change.
