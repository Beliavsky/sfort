! gfortran 17 and 16.2: a section of a deferred-length CHARACTER array in an
! output list, s(4:6), writes the first elements, s(1:3). Expected (ifx too):
!   abc
!   def
!   f
! M_strings' example/gfortran_bug.f90 shows it.
program gfortran_deferred_char_section_output
  implicit none
  character(len=:), allocatable :: s(:)
  s = [character(len=1) :: 'a', 'b', 'c', 'd', 'e', 'f']
  write (*, '(*(a))') s(1:3)
  write (*, '(*(a))') s(4:6)
  write (*, '(*(a))') s(6:6)
end program
