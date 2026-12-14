! CLASS(*) components of the elements of an array of derived type that is a
! function's result (as yaftree's keys()): assigned to an array, and named
! by ASSOCIATE; SELECT TYPE on items(i)%key. gfortran 16.2 and 17 crash
! compiling the ASSOCIATE (an internal compiler error, see
! docs/compiler-bugs.md); the .out file is ifx 2025's output.
! BACKEND-SKIP: gfortran crashes compiling this program
module class_star_component_array_result_m
implicit none
type :: item_t
  class(*), allocatable :: key, value
end type
contains
function keys() result(r)
  type(item_t), allocatable :: r(:)
  allocate (r(3))
  r(1)%key = 'abc'
  r(2)%key = 42
  r(3)%key = 2.5
end function
end module
program class_star_component_array_result
use class_star_component_array_result_m
implicit none
type(item_t), allocatable :: arr(:)
integer :: i
arr = keys()
do i = 1, size(arr)
  select type (key => arr(i)%key)
  type is (character(*)); print *, 'char ', key
  type is (integer); print *, 'int ', key
  class default; print *, 'other'
  end select
end do
associate (items => keys())
  do i = 1, size(items)
    select type (key => items(i)%key)
    type is (character(*)); print *, 'char ', key
    type is (integer); print *, 'int ', key
    class default; print *, 'other'
    end select
  end do
end associate
end program class_star_component_array_result
