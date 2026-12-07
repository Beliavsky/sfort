! rfortran: a BOZ constant assigned to a REAL variable (F2023) is converted as
! an integer value, not taken as the bits: F2023 makes x = z'3F800000' mean
! x = REAL(z'3F800000', KIND(x)), which is 1.0. rfortran prints 1.06535e9.
program rfortran_boz_real
implicit none
real :: x
x = z'3F800000'
print *, x
end program rfortran_boz_real
