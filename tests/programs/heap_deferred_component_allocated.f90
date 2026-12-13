! ALLOCATED of a deferred-length CHARACTER component of a heap object (a
! CLASS or ALLOCATABLE scalar): unallocated in a new object, copied by
! SOURCE= and assignment, and objects freed and allocated again.
module m
  type, abstract :: base
  end type
  type, extends(base) :: k
    character(:), allocatable :: value
  end type
contains
  logical function has(b)
    class(base), intent(in) :: b
    has = .false.
    select type (b)
    type is (k)
      has = allocated(b%value)
    end select
  end function
end module
program p
  use m
  class(base), allocatable :: x, y, w
  type(k), allocatable :: z, z2
  integer :: i
  allocate(k :: x)
  allocate(y, source=x)
  w = x
  print *, has(x), has(y), has(w)
  select type (x)
  type is (k)
    x%value = 'set'
  end select
  deallocate(y)
  allocate(y, source=x)
  print *, has(x), has(y), has(w)
  allocate(z)
  z2 = z
  print *, allocated(z%value), allocated(z2%value)
  do i = 1, 1000
    deallocate(z)
    allocate(z)
    z%value = repeat('a', mod(i, 7))
  end do
  print *, len(z%value)
end program
