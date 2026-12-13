! A scalar TARGET dummy given a component of an object allocated through a
! pointer: the call allocates enough objects to grow their heap, which
! moves its storage; the value set through the dummy still reaches the
! object (it is copied in and back).
module mhg
  implicit none
  type :: node
    integer :: v = 0
    type(node), pointer :: next => null()
  end type
contains
  subroutine grow_and_set(x)
    integer, target :: x
    type(node), pointer :: q
    integer :: i
    do i = 1, 1000
      allocate (q)
      q%v = i
    end do
    x = 42
  end subroutine
end module
program hg
  use mhg
  implicit none
  type(node), pointer :: p
  allocate (p)
  p%v = 1
  call grow_and_set(p%v)
  print *, p%v
end program
