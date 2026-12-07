! MAXLOC, MINLOC and FINDLOC with DIM= on arrays of rank 2 (once unsupported).
program array_locations
integer :: m(2, 2) = reshape([1, 4, 3, 2], [2, 2])
print *, maxloc(m), minloc(m), maxloc(m, dim=1), findloc([1, 2, 3], 2), findloc(m, 3, dim=1)
end program array_locations
