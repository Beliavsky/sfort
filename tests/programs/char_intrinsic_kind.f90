! KIND= of the CHARACTER intrinsics with INTEGER results (IACHAR, ICHAR, LEN,
! LEN_TRIM, INDEX, SCAN, VERIFY), and of ACHAR and CHAR (1), as M_strings
! uses iachar('A', kind=byte).
program char_intrinsic_kind
  use iso_fortran_env, only: int8, int16, int64
  implicit none
  integer(kind=int8), parameter :: diff = iachar('A', kind=int8) - iachar('a', kind=int8)
  character(len=*), parameter :: s = 'hello world'
  print *, diff, kind(diff), ichar('z', int16), kind(ichar('z', int16))
  print *, len(s, kind=int64), kind(len(s, int64)), len_trim(s, int8), index(s, 'o', .true., int16), &
           scan(s, 'w', kind=int8), verify(s, 'hel', kind=int16), achar(66, kind=1), char(67, 1)
  print *, iachar(['a', 'b'], kind=int8), kind(iachar(['a', 'b'], kind=int8))
end program
