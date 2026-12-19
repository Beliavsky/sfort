! gfortran's extensions with an exact standard equivalent: IARGC, GETARG,
! GETENV, LNBLNK, DFLOAT, DREAL, LSHIFT, RSHIFT, AND, OR, XOR (of INTEGER
! and of LOGICAL arguments), FLUSH and EXIT. The backend writes the
! standard forms.
program gnu_standard_forms
  implicit none
  character(20) :: arg, val
  integer :: n, i, j
  integer(8) :: k
  logical :: p, q
  n = iargc()
  print *, 'arguments:', n
  arg = 'unchanged'
  call getarg(1, arg)
  print *, '[', trim(arg), ']'
  call getarg(pos=2, value=arg)
  print *, '[', trim(arg), ']'
  val = 'unchanged'
  call getenv('SFORT_SURELY_UNSET_VARIABLE', val)
  print *, '[', trim(val), ']', lnblnk('abc   '), lnblnk('')
  i = 12
  j = 10
  k = -8
  print *, and(i, j), or(i, j), xor(i, j), and(k, 6_8), kind(and(k, 6_8))
  print *, lshift(-8, 2), rshift(-8, 2), rshift(8, 1), lshift(1, 31), rshift(k, 1)
  p = .true.
  q = .false.
  print *, and(p, q), or(p, q), xor(p, q), xor(p, p), and(p, q) .or. xor(p, q)
  print *, dfloat(i)/3, kind(dfloat(i)), dreal((1.5d0, 2d0)), kind(dreal((1d0, 2d0)))
  call flush(6)
  write (*, '(a)') 'before exit'
  if (n == 0) call exit(4)
  print *, 'not reached'
end program gnu_standard_forms
! EMIT-CONTAINS: n = command_argument_count()
! EMIT-CONTAINS: call get_command_argument(1, arg)
! EMIT-CONTAINS: call get_command_argument(number=2, value=arg)
! EMIT-CONTAINS: call get_environment_variable('SFORT_SURELY_UNSET_VARIABLE', val)
! EMIT-CONTAINS: len_trim('abc   ')
! EMIT-CONTAINS: iand(i, j), ior(i, j), ieor(i, j)
! EMIT-CONTAINS: shiftl(-8, 2), shifta(-8, 2)
! EMIT-CONTAINS: p .and. q, p .or. q, p .neqv. q
! EMIT-CONTAINS: real(i, kind=dp) / 3
! EMIT-CONTAINS: stop 4, quiet=.true.
! EMIT-LACKS: iargc
! EMIT-LACKS: call exit
