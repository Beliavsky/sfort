! Pointers to and ALLOCATABLE scalars of a type with ALLOCATABLE array and
! scalar components: objects in its heap, whose components are allocated,
! copied deeply (SOURCE=, assignment), freed with the object, and passed to
! a TYPE(t) dummy that reallocates them.
module m
  type node
    integer, allocatable :: v(:)
    real, allocatable :: s
    type(node), pointer :: next => null()
  end type
end module
program p
  use m
  type(node), pointer :: a, b, q
  type(node), allocatable :: c
  allocate(a)
  print *, allocated(a%v), allocated(a%s)
  allocate(a%v(3))
  a%v = [1, 2, 3]
  a%s = 2.5
  allocate(b)
  b%v = [10, 20]
  b%next => a
  q => b
  do while (associated(q))
    print *, size(q%v), q%v, allocated(q%s)
    q => q%next
  end do
  allocate(c, source=a)
  c%v(1) = 99
  print *, c%v, a%v, c%s
  b = a
  b%v(2) = -2
  print *, a%v, b%v
  deallocate(a)
  allocate(a)
  print *, allocated(a%v)
  a%v = [5]
  call grow(a)
  print *, a%v
contains
  subroutine grow(x)
    type(node), intent(inout) :: x
    x%v = [x%v, 7]
    if (.not. allocated(x%v)) stop 1
  end subroutine
end program
