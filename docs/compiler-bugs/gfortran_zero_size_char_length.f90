! A deferred-length array assigned a zero-size constructor of length 5 takes
! that length (F2018 10.2.1.3). gfortran 17 gives 0.
program zero_size_char_length
  implicit none
  character(:), allocatable :: s(:)
  s = [character(len=5) ::]
  print *, size(s), len(s)
end program
