! An array pointer initialized with an array target (F2008). gfortran 16 and
! 17 build a program that crashes (docs/compiler-bugs.md), so the expected
! output is in pointer_init_array.out (the values ifx 2025 prints).
! BACKEND-SKIP: gfortran crashes on an array pointer initialized with a target
module tables
implicit none
real, target :: table(4) = [1., 2., 3., 4.]
real, pointer :: pt(:) => table
end module tables

program pointer_init_array
use tables
implicit none
real, target :: grid(2, 3) = reshape([1., 2., 3., 4., 5., 6.], [2, 3])
real, pointer :: pg(:, :) => grid
print *, pt, size(pt)
pt(2) = 20
print *, table
print *, shape(pg), pg(2, 3)
end program pointer_init_array
