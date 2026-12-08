program p
type :: in
  integer :: k(2) = 5
end type
type(in) :: a(3)
print *, a(2)%k, a%k(1)
print *, a%k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: component_two_ranked_parts.f90:7:12: error: two or more parts of this reference have nonzero rank; only one part may be an array (or a section)
