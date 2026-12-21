! FINDLOC of a named constant REAL array for an INTEGER value, folded at
! compile time, finds nothing; for a variable, or for a REAL value, it finds
! the 7s. VALUE need only be in type conformance with ARRAY as for == (F2018
! 16.9.80), and 7.0 == 7. Expected: "2 1" on each line.
program gfortran_findloc_constant_mixed
implicit none
real, parameter :: rp(2,3) = reshape([1.,7.,7.,2.,0.,7.],[2,3])
real :: rv(2,3) = reshape([1.,7.,7.,2.,0.,7.],[2,3])
print *, findloc(rv, 7, dim=2)
print *, findloc(rp, 7, dim=2)
print *, findloc(rp, 7.0, dim=2)
print *, findloc(rp, 7)
end program gfortran_findloc_constant_mixed
