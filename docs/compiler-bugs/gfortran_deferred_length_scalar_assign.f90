! gfortran 17 and 16.2: assigning a scalar of another length to an allocated
! deferred-length CHARACTER array must reallocate it with the length of the
! scalar (F2018 10.2.1.3). gfortran keeps the old length. Expected: 1
! (ifx gives 1).
program gfortran_deferred_length_scalar_assign
  implicit none
  character(len=:), allocatable :: p(:)
  allocate (character(len=10) :: p(2))
  p = ' '
  print *, len(p)
end program
