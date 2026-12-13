! fortran_hash_table (commit a9d2c66), src/dictionary_m.f90:69, in djb2:
! r = r*33 + ichar(s(i:i)) overflows a default INTEGER for keys of more
! than about 6 characters; the hash relies on wrapping around. A Fortran
! INTEGER operation whose result is outside the kind's range is not
! defined. gfortran wraps (and with -ftrapv stops); sfort stops with
! "INTEGER overflow" (with -fwrapv it wraps, as gfortran does).
program fortran_hash_table_djb2_overflow
  implicit none
  integer :: r, i
  character(len=*), parameter :: s = 'overflowing'
  r = 5381
  do i = 1, len(s)
    r = r*33 + ichar(s(i:i))
  end do
  print *, modulo(r, 128)
end program fortran_hash_table_djb2_overflow
