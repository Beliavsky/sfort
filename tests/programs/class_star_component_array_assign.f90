! Assigning a whole array of structures with a CLASS(*) component copies
! each element's value: changing the source afterwards leaves the copy.
program class_star_component_array_assign
implicit none
type :: item_t
  class(*), allocatable :: key
end type
type(item_t), allocatable :: arr(:), b(:)
allocate (arr(2))
arr(1)%key = 'abc'
arr(2)%key = 42
b = arr
arr(2)%key = 1.5
select type (k => b(2)%key)
type is (integer); print *, k
end select
end program class_star_component_array_assign
