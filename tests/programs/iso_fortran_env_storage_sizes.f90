! The storage sizes of ISO_FORTRAN_ENV, in bits, as M_anything uses them.
program iso_fortran_env_storage_sizes
  use, intrinsic :: iso_fortran_env, only: csz => character_storage_size, numeric_storage_size, file_storage_size
  implicit none
  character(len=5) :: word = 'abcde'
  print *, csz, numeric_storage_size, file_storage_size
  print *, storage_size(word)/csz, storage_size(0)/numeric_storage_size
end program
