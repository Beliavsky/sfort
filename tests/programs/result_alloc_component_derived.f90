! ALLOCATED and ALLOCATE of an ALLOCATABLE component of derived type of a
! function result.
module m
implicit none
type :: d_t
   integer :: day = 0
end type d_t
type :: frame
   type(d_t), allocatable :: dates(:)
end type frame
contains
function mk(n) result(df_mean)
integer, intent(in) :: n
type(frame) :: df_mean
print *, allocated(df_mean%dates)
allocate (df_mean%dates(n))
if (allocated(df_mean%dates)) df_mean%dates%day = 7
end function mk
end module m
program result_alloc_component_derived
use m
type(frame) :: f
f = mk(2)
print *, f%dates%day
end program result_alloc_component_derived
