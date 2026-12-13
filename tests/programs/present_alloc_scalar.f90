! PRESENT of an OPTIONAL ALLOCATABLE scalar dummy.
program p
  integer, allocatable :: k
  call s()
  call s(k)
  print *, k
contains
  subroutine s(k)
    integer, allocatable, optional, intent(inout) :: k
    print *, present(k)
    if (present(k)) k = 5
  end subroutine
end program
