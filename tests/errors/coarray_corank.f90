program p
integer :: y[2, *]
y = 1
print *, y[1]
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_corank.f90:4:11: error: "y" has corank 2, but 1 cosubscripts are given
