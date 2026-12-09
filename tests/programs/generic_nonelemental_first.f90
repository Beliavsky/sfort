! A generic operator with elemental and nonelemental specifics: a matching
! nonelemental specific is chosen over the elemental one (15.5.5.2).
module m
implicit none
type :: frame
   integer, allocatable :: days(:)
end type frame
interface operator (.in.)
   module procedure day_in_df, day_in_df_vec, days_in_df_vec
end interface
contains
elemental logical function day_in_df(d, df)
integer, intent(in) :: d
type(frame), intent(in) :: df
day_in_df = any(df%days == d)
end function day_in_df
pure logical function day_in_df_vec(d, df_vec)
integer, intent(in) :: d
type(frame), intent(in) :: df_vec(:)
integer :: i
day_in_df_vec = .false.
do i = 1, size(df_vec)
   if (d .in. df_vec(i)) day_in_df_vec = .true.
end do
end function day_in_df_vec
pure function days_in_df_vec(ds, df_vec) result(tf)
integer, intent(in) :: ds(:)
type(frame), intent(in) :: df_vec(:)
logical :: tf(size(ds))
integer :: i
forall (i = 1:size(ds)) tf(i) = ds(i) .in. df_vec
end function days_in_df_vec
end module m
program generic_nonelemental_first
use m
implicit none
type(frame) :: v(2)
v(1)%days = [1, 2]
v(2)%days = [5]
print *, 3 .in. v, 5 .in. v, [1, 3, 5] .in. v, 2 .in. v(1)
end program generic_nonelemental_first
