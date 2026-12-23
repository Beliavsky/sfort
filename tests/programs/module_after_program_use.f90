! A main program that uses a module coming after it in the file. The standard
! does not order program units, but gfortran and ifx compile them in turn and
! reject this ("Cannot open module file"); sfort takes them in any order, and
! the backend writes the module first. module_after_program_use.out is the
! output with the module moved before the program.
program module_after_program_use
  use module_after_program_use_m, only: k, twice
  implicit none
  print *, k, twice(k)
end program module_after_program_use

module module_after_program_use_m
  implicit none
  integer :: k = 3
contains
  integer function twice(n)
    integer, intent(in) :: n
    twice = 2*n
  end function twice
end module module_after_program_use_m
! EMIT-CONTAINS: end module module_after_program_use_m
