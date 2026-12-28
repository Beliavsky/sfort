! -Wconversion: INTEGER arguments of MOD, MODULO or DIM of different kinds
! (gfortran's extension), both converted to the larger kind. A narrow
! argument may be one that overflows: in fortran-bug-checks, a variable
! changed to INTEGER(2) shows first in mod(it, 1000).
! SFORT-OPTIONS: -Wconversion
program warn_mod_kinds
    implicit none
    integer(2) :: it
    integer :: k
    it = 1234
    k = mod(it, 1000)
    print *, k, modulo(it, 10_2), dim(k, 1_8)
end program warn_mod_kinds
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_mod_kinds.f90:11:9: warning: the arguments of MOD have different kinds, INTEGER(2) and INTEGER(4): both are converted to INTEGER(4) [-Wconversion]
! (Then:)
! warn_mod_kinds.f90:12:35: warning: the arguments of DIM have different kinds, INTEGER(4) and INTEGER(8): both are converted to INTEGER(8) [-Wconversion]
