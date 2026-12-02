program p
implicit real (a-h, o-z), integer (i-n)
x = 2.5
i = 3
print *, x*i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_implicit.f90:2:10: error: only IMPLICIT NONE is supported
