! ASSOCIATE names for sections and whole arrays of derived type are
! variables: changes through them reach the array.
program associate_derived_section
implicit none
type :: item_t
  integer :: k = 0
end type
type(item_t) :: arr(4), whole(3)
arr%k = [1, 2, 3, 4]
associate (t => arr(2:3))
  t(1)%k = 20
  t%k = t%k + 1
end associate
print *, arr%k
associate (w => whole)
  w(2)%k = 9
end associate
print *, whole%k
end program associate_derived_section
