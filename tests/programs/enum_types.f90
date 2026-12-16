! Enumeration types (F2023): ordinals, comparisons, INT, HUGE, NEXT, PREVIOUS, typed constructors, SELECT CASE.
! gfortran 17 and ifx 2025 do not support them; values checked with rfortran.
program t
implicit none
enumeration type :: colour
  enumerator :: red, green, blue
end enumeration type
type(colour) :: c, arr(3)
integer :: st
c = green
print *, int(c), c == green, c < blue, int(huge(c))
write (*, '(i3)') c
c = next(c)
print *, int(c)
c = next(c, st)
print *, int(c), st
print *, int(colour(1)), int(previous(red, st)), st
arr = [colour :: red, blue, green]
print *, int(arr), arr == blue
select case (c)
case (red); print *, 'red'
case (green:blue); print *, 'green or blue'
end select
end program
! EMIT-CONTAINS: case (sfort_ord_green:sfort_ord_blue)
! EMIT-CONTAINS: type(colour), parameter :: red = colour(sfort_ord_red)
