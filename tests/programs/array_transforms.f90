! CSHIFT, EOSHIFT and RESHAPE options with DIM= on arrays of rank 2 (once unsupported).
program array_transforms
integer :: m(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
print *, cshift(m, 1, dim=2), eoshift(m, 1, dim=1), cshift(m, [1, 2], dim=2)
print *, reshape([1, 2, 3], [2, 2], pad=[0]), reshape([1, 2, 3, 4], [2, 2], order=[2, 1])
end program array_transforms
