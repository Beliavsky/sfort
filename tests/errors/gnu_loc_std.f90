! SFORT-OPTIONS: -std=f2018
! LOC is a GNU extension.
program gnu_loc_std
    implicit none
    integer :: n
    print *, loc(n)
end program gnu_loc_std
! EXPECT-EXIT: 1
! EXPECT-STDERR: gnu_loc_std.f90:6:14: error: intrinsic "loc" (a GNU extension; the standard has TRANSFER(C_LOC(x), 0_C_INTPTR_T), x a TARGET) is not standard Fortran, not allowed with -std=f2018
