! NULL() for an ALLOCATABLE component in a structure constructor (the
! component is unallocated): in assignments, array constructors, and initial
! values of scalars and arrays.
program constructor_null_allocatable
implicit none
type :: t
  integer, allocatable :: v(:)
  integer :: n = 0
end type
type :: u
  integer, pointer :: p => null()
  integer :: n = 0
end type
type(t) :: s, arr(2)
type(t) :: init_s = t(null(), 7)
type(t) :: init_arr(2) = [t(null(), 1), t(null(), 2)]
type(u) :: us = u(null(), 4)
s = t(null(), 7)
arr = [t(null(), 1), t([5, 6], 2)]
print *, s%n, allocated(s%v), arr%n, allocated(arr(1)%v), arr(2)%v
print *, init_s%n, allocated(init_s%v), init_arr%n, allocated(init_arr(2)%v)
print *, us%n, associated(us%p)
end program constructor_null_allocatable
