program p
implicit none
integer, kind :: j = 1
print *, j
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: kind_attribute_outside_type.f90:3:1: error: KIND and LEN are only for the type parameters of a parameterized derived type
