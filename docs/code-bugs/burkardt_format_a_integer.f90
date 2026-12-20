! John Burkardt's ellipsoid_grid_test.f90:83: write ( *, '(a)' ) '  We use
! N = ', n, with an INTEGER n (also ps_lg_align.f90:582): the format is
! used again for n, with A. gfortran prints n's bytes as characters. The A
! edit descriptor is for CHARACTER items (F2018 13.7.4); '(a,i8)' was meant.
program burkardt_format_a_integer
  implicit none
  integer :: n = 7
  write ( *, '(a)' ) '  We use N = ', n
end program burkardt_format_a_integer
