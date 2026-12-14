! MOVE_ALLOC of ALLOCATABLE arrays of derived type (with a deferred-length
! CHARACTER component): between variables and into an array component.
program move_alloc_derived_arrays
implicit none
type :: t
  integer :: k = 0
  character(:), allocatable :: s
end type
type :: h_t
  type(t), allocatable :: items(:)
end type
type(t), allocatable :: a(:), b(:)
type(h_t) :: h
allocate (a(3))
a%k = [1, 2, 3]
a(2)%s = 'two'
call move_alloc(a, b)
print *, allocated(a), b%k, b(2)%s
call move_alloc(b, h%items)
print *, allocated(b), h%items%k, h%items(2)%s
end program move_alloc_derived_arrays
