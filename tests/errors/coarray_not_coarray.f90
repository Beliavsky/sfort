program p
integer :: x
x = 1
print *, x[1]
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_not_coarray.f90:4:11: error: "x" is not a coarray, so it cannot have an image selector [...]
