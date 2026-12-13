! Deferred-length CHARACTER pointer arrays: whole arrays, sections (gfortran
! 16 and 17 store q(1) of q => a(2:3) into a(1); ifx gives the output in
! char_pointer_deferred_array.out, see docs/compiler-bugs.md) and ALLOCATE.
! BACKEND-SKIP: gfortran stores through a deferred-length CHARACTER pointer to a section wrongly
program p
  character(:), allocatable, target :: a(:)
  character(:), pointer :: q(:)
  a = ['ab', 'cd', 'ef']
  q => a
  print *, q, size(q), len(q)
  q => a(2:3)
  q(1) = 'XY'
  print *, a
  allocate(character(3) :: q(2))
  q = ['abc', 'def']
  print *, q, len(q)
end program
