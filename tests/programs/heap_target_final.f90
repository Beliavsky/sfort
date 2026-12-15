! TARGET variables of a type with an ALLOCATABLE array component and a
! FINAL subroutine, held in a heap since pointers target them: finalized
! on assignment and as INTENT(OUT) arguments, pointed to through TARGET
! dummies.
module fzm
  implicit none
  type :: t
    integer, allocatable :: a(:)
    integer :: id = 0
  contains
    final :: fin
  end type
  type(t), target :: mt
contains
  subroutine fin(x)
    type(t), intent(inout) :: x
    print *, 'final', x%id, allocated(x%a)
  end subroutine
  subroutine reset(x)
    type(t), intent(out) :: x
    x%id = -1
  end subroutine
  subroutine show(x)
    type(t), intent(in), target :: x
    type(t), pointer :: p
    p => x
    print *, 'show', p%id, size(p%a)
  end subroutine
end module
program p
  use fzm
  type(t), target :: v
  type(t) :: w
  type(t), pointer :: q
  v%id = 1
  v%a = [1, 2, 3]
  w%id = 2
  w%a = [4]
  call show(v)
  q => v
  v = w
  print *, q%id, q%a
  call reset(v)
  print *, v%id, allocated(v%a)
  mt%id = 5
  mt%a = [7, 8]
  call show(mt)
  mt = w
  print *, mt%id
end program
