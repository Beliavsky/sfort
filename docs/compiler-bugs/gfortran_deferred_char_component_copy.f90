! Copying a deferred-length CHARACTER array component into a deferred-length
! array variable, c = b%columns, then assigning an element of the copy.
! Expected: 4 3 [longs   abcd]; gfortran 17 gives [longlonglong].
program deferred_char_component_copy
  implicit none
  type :: table
    character(len=:), allocatable :: columns(:)
  end type
  type(table) :: b
  character(len=:), allocatable :: c(:)
  b%columns = ['long', 's   ', 'ijkl']
  c = b%columns
  c(3) = 'abcdefgh'
  print *, len(c), size(c), '[', c, ']'
end program
