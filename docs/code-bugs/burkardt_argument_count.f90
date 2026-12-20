! John Burkardt's geometry_test.f90:2753 (and 7 other programs: see
! code-bugs.md): call circle_lune_area_by_height_2d ( r, h, area ), but
! geometry.f90 has subroutine circle_lune_area_by_height_2d ( r, h ), which
! returns nothing. A reference must have an actual argument for each
! dummy, and no more (F2018 15.5.2.2).
program burkardt_argument_count
  implicit none
  real :: area = -1
  call lune ( 1.0, 0.5, area )
  print *, area
end program burkardt_argument_count
subroutine lune ( r, h )
  implicit none
  real r, h
  print *, r, h
end subroutine lune
