program p
implicit none
print *, ieee_is_nan(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ieee_without_use.f90:3:10: error: unknown function "ieee_is_nan"; a function from a module needs a USE statement
