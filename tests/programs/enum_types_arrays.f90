! Enumeration types (F2023): ALLOCATABLE and assumed-shape arrays, ELEMENTAL functions, PACK, MERGE.
! Values checked by hand (rfortran does not support all of it).
module days
implicit none
enumeration type :: day
  enumerator :: mon, tue, wed, thu, fri, sat, sun
end enumeration type day
type :: week
  type(day) :: off(2)
  integer :: n = 0
end type week
contains
elemental logical function weekend(d)
  type(day), intent(in) :: d
  weekend = d >= sat
end function
integer function count_after(ds, d)
  type(day), intent(in) :: ds(:)
  type(day), intent(in) :: d
  count_after = count(ds > d)
end function
function shifted(ds) result(r)
  type(day), intent(in) :: ds(:)
  type(day), allocatable :: r(:)
  integer :: i, st
  allocate (r(size(ds)))
  do i = 1, size(ds)
    r(i) = next(ds(i), st)
    if (st /= 0) r(i) = mon
  end do
end function
end module days

program t
use days
implicit none
type(day), allocatable :: ds(:)
type(day) :: one
type(week) :: w
integer :: i
ds = [(day(i), i = 1, 7)]
w%off = [sat, sun]
write (*, '(7l2)') weekend(ds)
write (*, '(i0)') count_after(ds, thu)
ds = shifted(ds)
write (*, '(7i2)') int(ds)
write (*, '(2i2,1x,i0)') int(w%off), w%n
w%off(1) = fri
write (*, "(2i2)") int(w%off)
one = ds(size(ds))
write (*, '(i0,1x,l1)') int(one), any(ds == one)
write (*, '(i0)') size(pack(ds, ds > wed))
write (*, '(7i2)') int(merge(ds, [day :: (mon, i = 1, 7)], weekend(ds)))
write (*, '(i0)') int(maxval(int(ds)))
end program t
