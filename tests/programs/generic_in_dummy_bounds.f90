! A generic function of derived-type dummies in the bounds of an
! explicit-shape dummy array, xcorr(num_var(aa), num_var(bb)).
module m
implicit none
type :: frame
   real, allocatable :: xx(:,:)
end type frame
interface num_var
   module procedure num_var_frame
end interface num_var
contains
pure integer function num_var_frame(df)
type(frame), intent(in) :: df
num_var_frame = size(df%xx, 2)
end function num_var_frame
subroutine corr_df(aa, bb, xcorr)
type(frame), intent(in) :: aa, bb
real, intent(out) :: xcorr(num_var(aa), num_var(bb))
print *, shape(xcorr)
xcorr = 1
end subroutine corr_df
end module m
program generic_in_dummy_bounds
use m
type(frame) :: a, b
real, allocatable :: c(:,:)
allocate (a%xx(5, 2), b%xx(5, 3), c(2, 3))
call corr_df(a, b, c)
print *, sum(c)
end program generic_in_dummy_bounds
