! MOD with INTEGER arguments of different kinds is gfortran's extension:
! the standard requires the same kind (F2018 16.9.135).
! SFORT-OPTIONS: -std=f2008
program mod_kinds_std
    implicit none
    integer(8) :: n
    n = 12345
    print *, mod(n, 2)
end program mod_kinds_std
! EXPECT-EXIT: 1
! EXPECT-STDERR: mod_kinds_std.f90:8:14: error: MOD with arguments of different kinds (INTEGER(8) and INTEGER(4)) is not standard Fortran, not allowed with -std=f2008
