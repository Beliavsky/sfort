program p
integer :: a(2), b
equivalence (a(2), b)
a = 0
b = 7
print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_equivalence.f90:3:1: error: EQUIVALENCE statements are not supported yet
