! Title: Enumeration types
! Standard: Fortran 2023
! An enumeration type is a new type whose values are its enumerators, in
! order: NEXT and PREVIOUS step through them, INT gives their position,
! HUGE the last one, and SELECT CASE and comparisons work on them.
program weekdays
implicit none
enumeration type :: day
   enumerator :: mon, tue, wed, thu, fri, sat, sun
end enumeration type
type(day) :: d
d = mon
do
   select case (d)
   case (sat, sun)
      print '(i0, a)', int(d), ' weekend'
   case default
      print '(i0, a)', int(d), ' weekday'
   end select
   if (d == huge(d)) exit
   d = next(d)
end do
print *, previous(wed) == tue, fri < sat
end program weekdays
