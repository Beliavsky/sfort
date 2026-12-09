! A pointer to a derived type with ALLOCATABLE components pointing to
! elements of an array of the type (a dummy argument and a local array):
! components read and changed through it, passed as an argument, compared
! with ASSOCIATED, nullified and copied to another pointer.
module series_ptr_mod
implicit none
type :: data_series
   character(len=8) :: title = ''
   character(len=4) :: sym = ''
   real, allocatable :: xx(:)
   logical, allocatable :: good(:)
end type data_series
contains
integer function num_obs(ds)
type(data_series), intent(in) :: ds
num_obs = 0
if (allocated(ds%xx)) num_obs = size(ds%xx)
end function num_obs

logical function allocated_ds(ds)
type(data_series), intent(in) :: ds
allocated_ds = allocated(ds%xx) .and. allocated(ds%good)
end function allocated_ds

subroutine write_vec(ds_vec)
type(data_series), intent(in), target :: ds_vec(:)
type(data_series), pointer :: ds
integer :: ids
do ids = 1, size(ds_vec)
   ds => ds_vec(ids)
   print *, num_obs(ds), allocated_ds(ds)
   if (allocated_ds(ds)) print '(a, 1x, a, 100f6.1)', trim(ds%title), ds%sym, ds%xx
   if (allocated_ds(ds)) print *, ds%good
end do
end subroutine write_vec
end module series_ptr_mod

program pointer_into_array_allocatable_components
use series_ptr_mod
implicit none
type(data_series), target :: v(3)
type(data_series), pointer :: p => null(), q => null()
integer :: i, k
do i = 1, 3
   v(i)%title = 'series'
   write (v(i)%sym, '(a,i0)') 's', i
   if (i /= 2) then
      v(i)%xx = [(real(10*i + k), k = 1, i)]
      v(i)%good = v(i)%xx > 20
   end if
end do
call write_vec(v)
print *, associated(p)
p => v(3)
print *, associated(p), p%sym, size(p%xx)
p%xx(1) = -1.0
p%title = 'changed'
print *, v(3)%xx, trim(v(3)%title)
q => p
print *, associated(q), q%sym, q%xx(1)
nullify (p)
print *, associated(p), associated(q)
p => v(1)
p%xx = [5.0, 6.0]
print *, size(v(1)%xx), v(1)%xx
end program pointer_into_array_allocatable_components
