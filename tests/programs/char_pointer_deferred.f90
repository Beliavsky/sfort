! Deferred-length CHARACTER scalar pointers: => to deferred-length and
! fixed-length scalars, array elements and other pointers; assignment through
! them keeps the target's length; ALLOCATE with a type-spec or SOURCE=,
! DEALLOCATE, null(), NULLIFY, ASSOCIATED, LEN, and passing them to
! CHARACTER(*) dummies.
program p
  character(:), allocatable, target :: s
  character(8), target :: f
  character(4), target :: arr(3)
  character(:), pointer :: q, r
  s = 'hello'
  f = 'fixed'
  arr = ['aaaa', 'bbbb', 'cccc']
  nullify(q)
  print *, associated(q)
  q => s
  q = 'ab'
  print *, '[', s, ']', len(s), len(q)
  q => f
  print *, '[', q, ']', len(q), associated(q, f), associated(q, s)
  r => q
  print *, associated(r, f), r(1:3)
  q => arr(2)
  q(1:1) = 'X'
  print *, arr, len(q)
  call show(q)
  call change(q)
  print *, arr
  allocate(q, source='from source')
  print *, q, len(q)
  deallocate(q)
  print *, associated(q)
  allocate(character(2) :: q)
  q = 'xyz'
  print *, '[', q, ']'
  q => null()
  print *, associated(q)
contains
  subroutine show(x)
    character(*), intent(in) :: x
    print *, 'show ', x, len(x)
  end subroutine
  subroutine change(x)
    character(*), intent(inout) :: x
    x = 'zz'
  end subroutine
end program
