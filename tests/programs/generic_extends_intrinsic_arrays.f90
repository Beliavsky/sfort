! Generics that extend the intrinsics ABS and ALLOCATED for a derived type:
! inside their module and outside it, with array arguments of the intrinsics.
module m
implicit none
type :: frame
   character(len=8) :: title = ''
   real, allocatable :: xx(:,:)
end type frame
interface abs
   module procedure abs_df
end interface abs
interface allocated
   module procedure allocated_df
end interface allocated
contains
function abs_df(df) result(df_abs)
type(frame), intent(in) :: df
type(frame) :: df_abs
df_abs = df
df_abs%xx = abs(df%xx)
df_abs%title = '|' // trim(df%title) // '|'
end function abs_df
logical function allocated_df(df)
type(frame), intent(in) :: df
allocated_df = allocated(df%xx)
end function allocated_df
integer function size_df(df)
type(frame), intent(in) :: df
if (.not. allocated(df)) then
   size_df = -1
else
   size_df = size(df%xx)
end if
end function size_df
end module m
program generic_extends_intrinsic_arrays
use m
type(frame) :: f, g
real, allocatable :: r(:)
print *, size_df(f), allocated(f)
f%xx = reshape([-1.0, 2.0, -3.0, 4.0], [2, 2])
f%title = 'f'
g = abs(f)
print *, g%title, g%xx, size_df(g), abs(-2.5)
r = abs([-1.0, 1.0])
print *, r, allocated(r)
end program generic_extends_intrinsic_arrays
