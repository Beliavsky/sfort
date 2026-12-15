! SFORT-OPTIONS: -fwrapv
! With -fwrapv, an INTEGER value converted to a kind whose range does not
! hold it keeps its low-order bits, as gfortran computes it (fhash's
! hash_string writes int(hash, int32) in hexadecimal).
program integer_conversion_wraparound
  use iso_fortran_env, only: int8, int16, int32, int64
  implicit none
  integer(int64) :: h
  character(len=10) :: s
  h = 36342608335481132_int64
  print *, int(h, int32), int(-h, int32), int(h, int16), int(h, int8)
  write (s, '(Z0)') int(h, int32)
  print *, s
  h = 2_int64**31
  print *, int(h, int32), int(h - 1, int32), int(-h - 1, int32)
end program
