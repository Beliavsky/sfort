! A deferred-length CHARACTER pointer array associated with a section,
! q => a(2:3), stores q(1) into a(1) instead of a(2). Expected: abXYef.
program gfortran_deferred_char_pointer_section
  implicit none
  character(:), allocatable, target :: a(:)
  character(:), pointer :: q(:)
  a = ['ab', 'cd', 'ef']
  q => a(2:3)
  q(1) = 'XY'
  print *, a
end program gfortran_deferred_char_pointer_section
