! --dep: statistics (stats_lib.f90) and the working_kinds it uses
! (kinds.f90) are found and read first; the intrinsic ISO_FORTRAN_ENV is not looked for.
program main
use, intrinsic :: iso_fortran_env, only: output_unit
use statistics ; use working_kinds, only: wp
implicit none
real(wp) :: x(4) = [1.0_wp, 2.0_wp, 3.0_wp, 4.5_wp]
write (output_unit, *) mean(x), kind(x)
end program main
