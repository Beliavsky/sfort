! SIZEOF is a GNU extension: an error with -std=.
! SFORT-OPTIONS: -std=f2018
program p
    implicit none
    real :: x
    print *, sizeof(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: gnu_sizeof_std.f90:6:14: error: intrinsic "sizeof" (a GNU extension; the standard has STORAGE_SIZE(x, 8)/8 * PRODUCT(SHAPE(x, KIND=8))) is not standard Fortran, not allowed with -std=f2018
