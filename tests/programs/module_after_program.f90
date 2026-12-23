! A module after the main program in the same file, used by an external
! procedure that follows it: program units may come in any order.
program module_after_program
  implicit none
  call show()
end program module_after_program

! The module's comment.
module module_after_program_m
  implicit none
  integer :: v = 555
end module module_after_program_m

subroutine show()
  use module_after_program_m, only: v
  implicit none
  print *, 'v =', v
end subroutine show
