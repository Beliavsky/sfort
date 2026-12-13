! ALLOCATE with SOURCE= of arrays of derived type with a deferred-length
! CHARACTER component: with bounds and without (F2008: the bounds of the
! source), into a variable, an ALLOCATABLE array component and the component
! of an element of an array of structures; assignment of such arrays, with
! components left unallocated, and ALLOCATED of an element's component.
module m
  type entry_t
    character(len=:), allocatable :: key
    integer :: n = 0
  end type
  type bucket_t
    type(entry_t), allocatable :: entries(:)
    integer :: sz = 0
  end type
  type dict_t
    type(bucket_t), allocatable :: buckets(:)
  end type
contains
  subroutine show(e)
    type(entry_t), intent(in) :: e
    if (allocated(e%key)) then
      print *, 'key ', e%key, e%n
    else
      print *, 'no key', e%n
    end if
  end subroutine
end module
program p
  use m
  type(dict_t) :: d
  type(bucket_t) :: tmp, b(2)
  type(entry_t), allocatable :: e(:), f(:), h(:)
  type(entry_t) :: g(2)
  integer :: i
  g(2)%key = 'bb'
  g(2)%n = 5
  f = g
  print *, allocated(f(1)%key), f(2)%key, f(2)%n
  allocate(h(2))
  h = g
  print *, allocated(h(1)%key), h(2)%key
  deallocate(h)
  allocate(h(2), source=g)
  print *, allocated(h(1)%key), h(2)%key, h(2)%n
  allocate(tmp%entries(2))
  tmp%entries(1)%key = 'a'
  tmp%entries(2)%key = 'bb'
  tmp%entries(2)%n = 5
  allocate(e, source=tmp%entries)
  print *, size(e), lbound(e), e(1)%key, e(2)%key, e(2)%n
  e = tmp%entries
  tmp%entries = e
  print *, tmp%entries(2)%key
  allocate(b(1)%entries(2), source=tmp%entries)
  print *, b(1)%entries(2)%key, b(1)%entries(2)%n
  allocate(d%buckets(3))
  allocate(d%buckets(2)%entries(2))
  d%buckets(2)%entries(1)%key = 'one'
  d%buckets(2)%entries(2)%n = 2
  print *, allocated(d%buckets(2)%entries(1)%key), allocated(d%buckets(2)%entries(2)%key)
  call show(d%buckets(2)%entries(2))
  d%buckets(2)%entries(2)%key = 'two'
  deallocate(tmp%entries)
  allocate(tmp%entries(0:2))
  do i = 1, 2
    tmp%entries(i-1)%key = d%buckets(2)%entries(i)%key
    tmp%entries(i-1)%n = d%buckets(2)%entries(i)%n
  end do
  tmp%entries(2)%key = 'three'
  deallocate(d%buckets(2)%entries)
  allocate(d%buckets(2)%entries, source=tmp%entries)
  print *, size(d%buckets(2)%entries), lbound(d%buckets(2)%entries), allocated(d%buckets(1)%entries)
  do i = 0, 2
    call show(d%buckets(2)%entries(i))
  end do
end program
