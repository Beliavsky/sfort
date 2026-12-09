! Generic functions in the bounds of an automatic array and of a function
! result (specification expressions), the generic extended in a second module.
module a_mod
implicit none
private
public :: ser, num_obs
type :: ser
   real, allocatable :: xx(:)
end type ser
interface num_obs
   module procedure num_obs_ser
end interface num_obs
contains
pure integer function num_obs_ser(s)
type(ser), intent(in) :: s
num_obs_ser = size(s%xx)
end function num_obs_ser
end module a_mod
module b_mod
use a_mod, only: ser, num_obs
implicit none
private
public :: frame, num_obs, f
type :: frame
   real, allocatable :: xx(:,:)
end type frame
interface num_obs
   module procedure num_obs_frame
end interface num_obs
contains
pure integer function num_obs_frame(df)
type(frame), intent(in) :: df
num_obs_frame = size(df%xx, 1)
end function num_obs_frame
integer function f(df)
type(frame), intent(in) :: df
integer :: i
do i = 1, num_obs(df)
   continue
end do
f = sum(g(df))
end function f
function g(df) result(r)
type(frame), intent(in) :: df
integer :: r(num_obs(df))
integer :: i
r = [(i, i = 1, size(r))]
end function g
end module b_mod
program generic_in_declaration_bound
use b_mod
type(frame) :: d
allocate (d%xx(4, 2))
print *, f(d), num_obs(d)
end program generic_in_declaration_bound
