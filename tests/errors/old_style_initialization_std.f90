! SFORT-OPTIONS: -std=f2018
! Old-style initialization, integer n /1/, is a GNU extension.
program old_style_initialization_std
    implicit none
    integer n /1/
    print *, n
end program old_style_initialization_std
! EXPECT-EXIT: 1
! EXPECT-STDERR: old_style_initialization_std.f90:5:15: error: old-style initialization, as in INTEGER n /1/, is not standard Fortran, not allowed with -std=f2018
