! ALLOCATE (character(len=n) :: x(m)) of a deferred-length array gives its
! elements length n; a later assignment of values of another length gives
! it that length (also after MOVE_ALLOC, as M_list's insert does).
program allocate_typespec_deferred_length
  implicit none
  character(len=:), allocatable :: x(:), z(:), temp(:), list(:), kludge(:)
  integer :: n
  n = 5
  allocate (character(len=n) :: x(3))
  print *, len(x), size(x)
  x(2) = 'abcdefgh'
  print *, '[', x(2), ']', len(x)
  allocate (character(len=7) :: z(0))
  print *, len(z), size(z)
  x = [character(len=2) :: 'p', 'q']
  print *, len(x), size(x), '[', x, ']'
  allocate (character(len=4) :: temp(2))
  temp = ['ab', 'cd']
  call move_alloc(from=temp, to=list)
  print *, len(list), size(list)
  kludge = [character(len=9) :: list]
  list = kludge
  print *, len(list), size(list), '[', list, ']'
end program
